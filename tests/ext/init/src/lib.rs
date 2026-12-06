//! テスト用の、import を持たず _initialize を公開するモジュール
/// 受け渡しの形の版 (仕様「拡張」D55)。Rana はこれが 2 でないモジュールを読み込まない (0.23 で版 2)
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

static mut RET: [u32; 2] = [0, 0];
static mut COUNT: u32 = 0;

fn ret(v: Vec<u8>) -> i32 {
    let b = v.into_boxed_slice();
    let len = b.len() as u32;
    let p = Box::into_raw(b) as *mut u8 as u32;
    unsafe {
        RET = [p, len];
        std::ptr::addr_of!(RET) as i32
    }
}


/// 呼ぶたびに作り直したインスタンスでも、最初に一度 _initialize が呼ばれる
#[no_mangle]
pub extern "C" fn _initialize() {
    unsafe { COUNT += 10 }
}

/// COUNT を1増やして Int で返す。import を持たないので呼ぶたびに戻り、いつも 11
#[no_mangle]
pub extern "C" fn count(_p: i32, _n: i32) -> i32 {
    unsafe {
        COUNT += 1;
        let mut o = vec![0u8];
        o.extend_from_slice(&4u32.to_le_bytes());
        o.extend_from_slice(&COUNT.to_le_bytes());
        o.extend_from_slice(&1u32.to_le_bytes()); // 分母 1
        o.push(1);
        ret(o)
    }
}

static mut FREED: u32 = 0;

/// 処理系が引数と結果の場所を返すときに呼ぶ (0.26、D-3)。呼ばれた回数を数える
#[no_mangle]
pub extern "C" fn dealloc(_p: i32, _n: i32) {
    unsafe { FREED += 1 }
}

/// dealloc が呼ばれた回数を Num で返す
#[no_mangle]
pub extern "C" fn freed(_p: i32, _n: i32) -> i32 {
    unsafe {
        let mut o = vec![0u8];
        o.extend_from_slice(&4u32.to_le_bytes());
        o.extend_from_slice(&FREED.to_le_bytes());
        o.extend_from_slice(&1u32.to_le_bytes());
        o.push(1);
        ret(o)
    }
}
