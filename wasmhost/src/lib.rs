//! Rana の wasm の拡張 (仕様「拡張」) を動かす部分。
//! wasmtime を包み、OCaml の C のスタブから呼ぶ関数を公開する。
//!
//! - import を持たないモジュールの関数は、呼ぶたびに新しく作ったインスタンスで呼ぶ
//!   (モジュールの状態を、読み込んだ直後の状態に戻す)。
//! - import を持つモジュールの関数は、WASI 0.1 (preview1) の import を用意した
//!   インスタンスを1つ作り、プログラムの実行の間それを使い続ける。
//! - 値の受け渡しは仕様「受け渡しの形」のとおり: alloc で確保した場所に引数のバイト列を書き、
//!   関数を (i32 位置, i32 長さ) -> i32 として呼ぶ。返り値の位置にある 8 バイトが、結果の位置と長さ。

use std::sync::OnceLock;
use wasmtime::{Engine, Instance, Linker, Memory, Module, Store};
use wasmtime_wasi::p1::{self, WasiP1Ctx};
use wasmtime_wasi::{FsPerms, WasiCtxBuilder};

#[repr(C)]
pub struct RwBuf {
    ptr: *mut u8,
    len: usize,
}

impl RwBuf {
    fn from_vec(v: Vec<u8>) -> RwBuf {
        let mut b = v.into_boxed_slice();
        let r = RwBuf { ptr: b.as_mut_ptr(), len: b.len() };
        std::mem::forget(b);
        r
    }
    fn from_str(s: &str) -> RwBuf {
        RwBuf::from_vec(s.as_bytes().to_vec())
    }
}

pub struct Host {
    module: Module,
    has_imports: bool,
    io: Option<(Store<WasiP1Ctx>, Instance)>,
    /// WASI に渡す引数 (argv[0] を含む) と環境変数。rw_set_wasi で処理系 (OCaml の側) が決める
    wasi_args: Vec<String>,
    wasi_env: Vec<(String, String)>,
}

fn engine() -> &'static Engine {
    static E: OnceLock<Engine> = OnceLock::new();
    E.get_or_init(Engine::default)
}

unsafe fn slice<'a>(p: *const u8, n: usize) -> &'a [u8] {
    if n == 0 { &[] } else { std::slice::from_raw_parts(p, n) }
}

/// モジュールを読み込む。失敗したら null を返し、err に説明を書く
#[no_mangle]
pub unsafe extern "C" fn rw_load(bytes: *const u8, len: usize, err: *mut RwBuf) -> *mut Host {
    match Module::new(engine(), slice(bytes, len)) {
        Ok(module) => {
            let has_imports = module.imports().len() > 0;
            Box::into_raw(Box::new(Host { module, has_imports, io: None, wasi_args: Vec::new(), wasi_env: Vec::new() }))
        }
        Err(e) => {
            *err = RwBuf::from_str(&format!("{e:#}"));
            std::ptr::null_mut()
        }
    }
}

/// import の一覧 ("モジュール\t名前" を改行で区切ったもの)
#[no_mangle]
pub unsafe extern "C" fn rw_imports(h: *mut Host) -> RwBuf {
    let h = &*h;
    let s: Vec<String> = h.module.imports().map(|i| format!("{}\t{}", i.module(), i.name())).collect();
    RwBuf::from_str(&s.join("\n"))
}

/// 公開している関数の名前 (改行で区切ったもの)
#[no_mangle]
pub unsafe extern "C" fn rw_exports(h: *mut Host) -> RwBuf {
    let h = &*h;
    let s: Vec<String> = h
        .module
        .exports()
        .filter(|e| e.ty().func().is_some())
        .map(|e| e.name().to_string())
        .collect();
    RwBuf::from_str(&s.join("\n"))
}

/// WASI に渡す引数と環境変数を決める。どちらも NUL で区切った UTF-8 の並び (環境変数は "名前=値")。
/// インスタンスを作る前 (最初の rw_call の前) に呼ぶ
#[no_mangle]
pub unsafe extern "C" fn rw_set_wasi(h: *mut Host, args: *const u8, args_len: usize, env: *const u8, env_len: usize) {
    let h = &mut *h;
    let split = |b: &[u8]| -> Vec<String> {
        if b.is_empty() { Vec::new() } else { b.split(|c| *c == 0).map(|x| String::from_utf8_lossy(x).into_owned()).collect() }
    };
    h.wasi_args = split(slice(args, args_len));
    h.wasi_env = split(slice(env, env_len))
        .into_iter()
        .map(|kv| match kv.split_once('=') { Some((k, v)) => (k.to_string(), v.to_string()), None => (kv, String::new()) })
        .collect();
}

#[no_mangle]
pub unsafe extern "C" fn rw_free(b: RwBuf) {
    if !b.ptr.is_null() {
        drop(Box::from_raw(std::slice::from_raw_parts_mut(b.ptr, b.len)));
    }
}

enum Fail {
    Trap(String),
    Exit(i32),
}

fn fail(e: wasmtime::Error) -> Fail {
    if let Some(x) = e.downcast_ref::<wasmtime_wasi::I32Exit>() {
        return Fail::Exit(x.0);
    }
    Fail::Trap(format!("{e:#}"))
}

fn call_in<T>(store: &mut Store<T>, inst: &Instance, fname: &str, args: &[u8]) -> Result<Vec<u8>, Fail> {
    let mem: Memory = inst
        .get_memory(&mut *store, "memory")
        .ok_or_else(|| Fail::Trap("the module does not export memory".into()))?;
    let alloc = inst
        .get_typed_func::<i32, i32>(&mut *store, "alloc")
        .map_err(|_| Fail::Trap("the module does not export alloc : (i32) -> i32".into()))?;
    let f = inst
        .get_typed_func::<(i32, i32), i32>(&mut *store, fname)
        .map_err(|_| Fail::Trap(format!("the module does not export the function {fname} : (i32, i32) -> i32")))?;
    let p = alloc.call(&mut *store, args.len() as i32).map_err(fail)?;
    mem.write(&mut *store, p as u32 as usize, args)
        .map_err(|_| Fail::Trap("the argument location is outside the memory".into()))?;
    let r = f.call(&mut *store, (p, args.len() as i32)).map_err(fail)?;
    let mut head = [0u8; 8];
    mem.read(&*store, r as u32 as usize, &mut head)
        .map_err(|_| Fail::Trap("the result location is outside the memory".into()))?;
    let pos = u32::from_le_bytes(head[0..4].try_into().unwrap()) as usize;
    let len = u32::from_le_bytes(head[4..8].try_into().unwrap()) as usize;
    let mut out = vec![0u8; len];
    mem.read(&*store, pos, &mut out)
        .map_err(|_| Fail::Trap("the result bytes are outside the memory".into()))?;
    // dealloc : (i32 位置, i32 大きさ) -> () を公開していれば、引数と結果の場所を返す (0.26、D-3)
    if let Ok(dealloc) = inst.get_typed_func::<(i32, i32), ()>(&mut *store, "dealloc") {
        dealloc.call(&mut *store, (p, args.len() as i32)).map_err(fail)?;
        dealloc.call(&mut *store, (pos as i32, len as i32)).map_err(fail)?;
    }
    Ok(out)
}

/// モジュールが _initialize を公開していれば呼ぶ
fn initialize<T>(store: &mut Store<T>, inst: &Instance) -> Result<(), Fail> {
    if let Ok(init) = inst.get_typed_func::<(), ()>(&mut *store, "_initialize") {
        init.call(&mut *store, ()).map_err(fail)?;
    }
    Ok(())
}

fn call(h: &mut Host, fname: &str, args: &[u8], io: bool) -> Result<Vec<u8>, Fail> {
    if !io && !h.has_imports {
        // Io なしで宣言した関数 (import を持たないモジュールだけ): 呼ぶたびに読み込んだ直後の状態から始める。
        // Io で宣言した関数のインスタンスとは別 (0.26、C-2)
        let mut store = Store::new(engine(), ());
        let inst = Instance::new(&mut store, &h.module, &[]).map_err(fail)?;
        initialize(&mut store, &inst)?;
        call_in(&mut store, &inst, fname, args)
    } else {
        // Io で宣言した関数: モジュールのファイルごとに1つのインスタンスを実行の間使い続ける
        if h.io.is_none() {
            let mut linker: Linker<WasiP1Ctx> = Linker::new(engine());
            p1::add_to_linker_sync(&mut linker, |t| t).map_err(fail)?;
            // wasmtime の proc_exit は 126 以上を trap にするが、仕様では終了コードとして扱う
            // (0〜255 の外は処理系の側で 1 にする)。u32 の値をそのまま i32 として渡す
            linker.allow_shadowing(true);
            linker
                .func_wrap("wasi_snapshot_preview1", "proc_exit", |code: i32| -> wasmtime::Result<()> {
                    Err(wasmtime_wasi::I32Exit(code).into())
                })
                .map_err(fail)?;
            let mut b = WasiCtxBuilder::new();
            b.inherit_stdio();
            // 引数と環境変数は、プログラムが io.args と io.env で見るものと同じもの (N41)。
            // 処理系 (OCaml の側) が rw_set_wasi で渡す
            b.args(&h.wasi_args);
            b.envs(&h.wasi_env);
            b.preopened_dir(".", ".", FsPerms::ReadWrite).map_err(fail)?;
            let mut store = Store::new(engine(), b.build_p1());
            let inst = linker.instantiate(&mut store, &h.module).map_err(fail)?;
            // インスタンスを作ったときに一度だけ _initialize を呼ぶ (仕様「拡張」)
            initialize(&mut store, &inst)?;
            h.io = Some((store, inst));
        }
        let (store, inst) = h.io.as_mut().unwrap();
        let inst = *inst;
        call_in(store, &inst, fname, args)
    }
}

/// 受け渡しの形の版 (ranuncula_abi_version : () -> i32、仕様「拡張」D55) を読む。
/// 0: 成功 (version に版)、1: 公開していないか型が違う、2: 呼べなかった (err に説明)。
/// 版を読むためだけのインスタンスを作る (_initialize は呼ばない。import は呼ぶと trap になる関数で埋める)
#[no_mangle]
pub unsafe extern "C" fn rw_abi_version(h: *mut Host, version: *mut i32, err: *mut RwBuf) -> i32 {
    let h = &*h;
    let ok_type = h.module.exports().any(|e| {
        e.name() == "ranuncula_abi_version"
            && e.ty().func().map_or(false, |f| f.params().len() == 0 && f.results().len() == 1 && matches!(f.results().next(), Some(wasmtime::ValType::I32)))
    });
    if !ok_type {
        return 1;
    }
    let mut store = Store::new(engine(), ());
    let mut linker: Linker<()> = Linker::new(engine());
    let r = (|| -> wasmtime::Result<i32> {
        linker.define_unknown_imports_as_traps(&h.module)?;
        let inst = linker.instantiate(&mut store, &h.module)?;
        let f = inst.get_typed_func::<(), i32>(&mut store, "ranuncula_abi_version")?;
        f.call(&mut store, ())
    })();
    match r {
        Ok(v) => {
            *version = v;
            0
        }
        Err(e) => {
            *err = RwBuf::from_str(&format!("{e:#}"));
            2
        }
    }
}

/// 関数を呼ぶ。0: 成功 (out は結果のバイト列)、1: 失敗 (out は説明)、2: proc_exit (out は終了コードの10進数)
#[no_mangle]
pub unsafe extern "C" fn rw_call(
    h: *mut Host,
    fname: *const u8,
    fname_len: usize,
    args: *const u8,
    args_len: usize,
    io: i32,
    out: *mut RwBuf,
) -> i32 {
    let h = &mut *h;
    let fname = String::from_utf8_lossy(slice(fname, fname_len)).into_owned();
    match call(h, &fname, slice(args, args_len), io != 0) {
        Ok(v) => {
            *out = RwBuf::from_vec(v);
            0
        }
        Err(Fail::Trap(m)) => {
            *out = RwBuf::from_str(&m);
            1
        }
        Err(Fail::Exit(c)) => {
            *out = RwBuf::from_str(&c.to_string());
            2
        }
    }
}
