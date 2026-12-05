//! テスト用: ranuncula_abi_version が 1 以外 (2) を返すモジュール (D55。読み込みの段階でエラーになる)
#[no_mangle]
pub extern "C" fn ranuncula_abi_version() -> i32 {
    2
}

#[no_mangle]
pub extern "C" fn alloc(n: i32) -> i32 {
    let mut v: Vec<u8> = Vec::with_capacity(n.max(1) as usize);
    let p = v.as_mut_ptr();
    std::mem::forget(v);
    p as i32
}

#[no_mangle]
pub extern "C" fn answer(_p: i32, _n: i32) -> i32 {
    0
}
