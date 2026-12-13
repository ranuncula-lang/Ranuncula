//! The part of Rana that runs wasm extensions (reference "Extensions").
//! Wraps wasmtime and exposes functions called from OCaml's C stubs.
//!
//! - Functions of modules without imports are called on a newly created instance every time
//!   (the module's state goes back to the state right after loading).
//! - For functions of modules with imports, one instance with the WASI 0.1 (preview1) imports
//!   is created and kept for the whole run of the program.
//! - Values are passed as in reference "Passing format": the argument bytes are written to memory obtained with alloc,
//!   and the function is called as (i32 offset, i32 length) -> i32. The 8 bytes at the returned offset are the result's offset and length.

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
    /// arguments (including argv[0]) and environment variables passed to WASI. Set by the implementation (the OCaml side) with rw_set_wasi
    wasi_args: Vec<String>,
    wasi_env: Vec<(String, String)>,
}

/// B4: by default wasmtime reserves more than 4 GiB of address space per linear memory (plus guard pages), which fails
/// under an address-space limit such as `ulimit -v`. Under such a limit, reserve only what the memory needs (it is moved
/// when it grows, and accesses are bounds-checked explicitly, which is slower), so the address space used follows the
/// memory actually used. Without a limit, keep the default (faster: no explicit bounds checks).
fn address_space_limited() -> bool {
    // Linux: the line "Max address space  <soft>  <hard>  bytes" of /proc/self/limits
    match std::fs::read_to_string("/proc/self/limits") {
        Ok(s) => s
            .lines()
            .find(|l| l.starts_with("Max address space"))
            .and_then(|l| l.split_whitespace().nth(3))
            .map_or(false, |soft| soft != "unlimited" && soft.parse::<u64>().map_or(false, |n| n < (64u64 << 30))),
        Err(_) => false,
    }
}

fn engine() -> &'static Engine {
    static E: OnceLock<Engine> = OnceLock::new();
    E.get_or_init(|| {
        if !address_space_limited() {
            return Engine::default();
        }
        let mut c = wasmtime::Config::new();
        c.memory_reservation(0);
        c.memory_guard_size(0);
        c.memory_reservation_for_growth(1 << 20);
        c.memory_may_move(true);
        Engine::new(&c).unwrap_or_default()
    })
}

unsafe fn slice<'a>(p: *const u8, n: usize) -> &'a [u8] {
    if n == 0 { &[] } else { std::slice::from_raw_parts(p, n) }
}

/// Load a module. On failure return null and write a description to err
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

/// list of imports ("module\tname" separated by line feeds)
#[no_mangle]
pub unsafe extern "C" fn rw_imports(h: *mut Host) -> RwBuf {
    let h = &*h;
    let s: Vec<String> = h.module.imports().map(|i| format!("{}\t{}", i.module(), i.name())).collect();
    RwBuf::from_str(&s.join("\n"))
}

/// names of exported functions (separated by line feeds)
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

/// Set the arguments and environment variables passed to WASI. Both are NUL-separated UTF-8 ("name=value" for environment variables).
/// Call before creating an instance (before the first rw_call)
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
    // if dealloc : (i32 offset, i32 size) -> () is exported, release the argument and result areas (0.26, D-3)
    if let Ok(dealloc) = inst.get_typed_func::<(i32, i32), ()>(&mut *store, "dealloc") {
        dealloc.call(&mut *store, (p, args.len() as i32)).map_err(fail)?;
        dealloc.call(&mut *store, (pos as i32, len as i32)).map_err(fail)?;
    }
    Ok(out)
}

/// call _initialize if the module exports it
fn initialize<T>(store: &mut Store<T>, inst: &Instance) -> Result<(), Fail> {
    if let Ok(init) = inst.get_typed_func::<(), ()>(&mut *store, "_initialize") {
        init.call(&mut *store, ()).map_err(fail)?;
    }
    Ok(())
}

fn call(h: &mut Host, fname: &str, args: &[u8], io: bool) -> Result<Vec<u8>, Fail> {
    if !io && !h.has_imports {
        // functions declared without Io (only modules without imports): start from the freshly loaded state on every call.
        // separate from the instance of functions declared with Io (0.26, C-2)
        let mut store = Store::new(engine(), ());
        let inst = Instance::new(&mut store, &h.module, &[]).map_err(fail)?;
        initialize(&mut store, &inst)?;
        call_in(&mut store, &inst, fname, args)
    } else {
        // functions declared with Io: one instance per module file, kept for the whole run
        if h.io.is_none() {
            let mut linker: Linker<WasiP1Ctx> = Linker::new(engine());
            p1::add_to_linker_sync(&mut linker, |t| t).map_err(fail)?;
            // wasmtime's proc_exit traps for 126 or more, but the reference treats it as an exit code
            // (values outside 0-255 become 1 on the implementation side). Pass the u32 value as is as an i32
            linker.allow_shadowing(true);
            linker
                .func_wrap("wasi_snapshot_preview1", "proc_exit", |code: i32| -> wasmtime::Result<()> {
                    Err(wasmtime_wasi::I32Exit(code).into())
                })
                .map_err(fail)?;
            let mut b = WasiCtxBuilder::new();
            b.inherit_stdio();
            // arguments and environment variables are the same as the program sees with io.args and io.env (N41).
            // passed by the implementation (the OCaml side) with rw_set_wasi
            b.args(&h.wasi_args);
            b.envs(&h.wasi_env);
            b.preopened_dir(".", ".", FsPerms::ReadWrite).map_err(fail)?;
            let mut store = Store::new(engine(), b.build_p1());
            let inst = linker.instantiate(&mut store, &h.module).map_err(fail)?;
            // call _initialize once when the instance is created (reference "Extensions")
            initialize(&mut store, &inst)?;
            h.io = Some((store, inst));
        }
        let (store, inst) = h.io.as_mut().unwrap();
        let inst = *inst;
        call_in(store, &inst, fname, args)
    }
}

/// Read the version of the passing format (ranuncula_abi_version : () -> i32, reference "Extensions" D55).
/// 0: success (version holds it), 1: not exported or wrong type, 2: could not be called (err holds a description).
/// Creates an instance only to read the version (_initialize is not called; imports are filled with functions that trap when called)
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

/// Call a function. 0: success (out is the result bytes), 1: failure (out is a description), 2: proc_exit (out is the exit code in decimal)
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
