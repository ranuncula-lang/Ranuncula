//! テスト用の、WASI でない import を持つモジュール
#[link(wasm_import_module = "env")]
extern "C" {
    fn host_thing() -> i32;
}

#[no_mangle]
pub extern "C" fn alloc(n: i32) -> i32 {
    unsafe { host_thing() + n }
}

#[no_mangle]
pub extern "C" fn f(_p: i32, _n: i32) -> i32 {
    0
}
