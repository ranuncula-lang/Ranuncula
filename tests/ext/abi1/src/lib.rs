//! テスト用: ranuncula_abi_version が古い版 1 を返すモジュール (0.23 から版 2。読み込みの段階でエラーになる)
#[no_mangle]
pub extern "C" fn ranuncula_abi_version() -> i32 {
    1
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
