//! テスト用の、WASI でない import を持つモジュール
#[link(wasm_import_module = "env")]
extern "C" {
    fn host_thing() -> i32;
}

/// 受け渡しの形の版 (仕様「拡張」D55)。Rana はこれが 2 でないモジュールを読み込まない (0.23 で版 2)
#[no_mangle]
pub extern "C" fn ranuncula_abi_version() -> i32 {
    2
}

#[no_mangle]
pub extern "C" fn alloc(n: i32) -> i32 {
    unsafe { host_thing() + n }
}

#[no_mangle]
pub extern "C" fn f(_p: i32, _n: i32) -> i32 {
    0
}
