//! Ranuncula の標準の拡張: 正規表現 (仕様「正規表現」「標準の拡張」)。
//! import を持たない wasm32 のモジュールで、仕様「受け渡しの形」で値をやりとりする。
//!
//! 関数 (Ranuncula の側の型で書く。Regex は確かめ済みのパターンの Text として渡す):
//!   compile  : -> Text (Result Unit Text)              正しければ ok unit、正しくなければ err 説明
//!   matches  : -> Text Text Bool                       全体が合うか
//!   find     : -> Text Text (Maybe Text)
//!   find_all : -> Text Text (List Text)
//!   groups   : -> Text Text (Maybe (List (Maybe Text)))
//!   named_groups : -> Text Text (Maybe (List (Pair Text Text)))  名前の順。合わなかったグループは含めない
//!   replace  : -> Text Text Text Text                  パターン、置き換え先、対象
//!   split    : -> Text Text (List Text)

use regex::Regex;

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

/// 結果のバイト列を置き、その位置と長さを並べた 8 バイトの場所の位置を返す
fn ret(v: Vec<u8>) -> i32 {
    let b = v.into_boxed_slice();
    let len = b.len() as u32;
    let p = Box::into_raw(b) as *mut u8 as u32;
    unsafe {
        RET = [p, len];
        std::ptr::addr_of!(RET) as i32
    }
}

struct Reader<'a> {
    b: &'a [u8],
    i: usize,
}

impl<'a> Reader<'a> {
    fn u32(&mut self) -> u32 {
        let v = u32::from_le_bytes(self.b[self.i..self.i + 4].try_into().unwrap());
        self.i += 4;
        v
    }
    fn text(&mut self) -> String {
        let n = self.u32() as usize;
        let s = String::from_utf8_lossy(&self.b[self.i..self.i + n]).into_owned();
        self.i += n;
        s
    }
}

fn args<'a>(p: i32, n: i32) -> Reader<'a> {
    let b = unsafe { std::slice::from_raw_parts(p as usize as *const u8, n as usize) };
    Reader { b, i: 0 }
}

fn w_u32(o: &mut Vec<u8>, v: u32) {
    o.extend_from_slice(&v.to_le_bytes());
}
fn w_text(o: &mut Vec<u8>, s: &str) {
    w_u32(o, s.len() as u32);
    o.extend_from_slice(s.as_bytes());
}
/// List Text: cons (1) が続き、nil (0) で終わる
fn w_list(o: &mut Vec<u8>, items: &[&str]) {
    for s in items {
        w_u32(o, 1);
        w_text(o, s);
    }
    w_u32(o, 0);
}

/// 確かめ済みのパターン (#re か regex.compile を通ったもの) を作る
fn re(p: &str) -> Regex {
    Regex::new(p).expect("確かめ済みのパターン")
}

#[no_mangle]
pub extern "C" fn compile(p: i32, n: i32) -> i32 {
    let mut a = args(p, n);
    let pat = a.text();
    let mut o = Vec::new();
    match Regex::new(&pat) {
        Ok(_) => {
            w_u32(&mut o, 0); // ok
            w_u32(&mut o, 0); // unit
        }
        Err(e) => {
            w_u32(&mut o, 1);
            w_text(&mut o, &e.to_string());
        }
    }
    ret(o)
}

#[no_mangle]
pub extern "C" fn matches(p: i32, n: i32) -> i32 {
    let mut a = args(p, n);
    let pat = a.text();
    let s = a.text();
    let r = re(&format!(r"\A(?:{pat})\z"));
    let mut o = Vec::new();
    w_u32(&mut o, if r.is_match(&s) { 0 } else { 1 }); // Bool: true は 0、false は 1
    ret(o)
}

#[no_mangle]
pub extern "C" fn find(p: i32, n: i32) -> i32 {
    let mut a = args(p, n);
    let r = re(&a.text());
    let s = a.text();
    let mut o = Vec::new();
    match r.find(&s) {
        Some(m) => {
            w_u32(&mut o, 1);
            w_text(&mut o, m.as_str());
        }
        None => w_u32(&mut o, 0),
    }
    ret(o)
}

#[no_mangle]
pub extern "C" fn find_all(p: i32, n: i32) -> i32 {
    let mut a = args(p, n);
    let r = re(&a.text());
    let s = a.text();
    let items: Vec<&str> = r.find_iter(&s).map(|m| m.as_str()).collect();
    let mut o = Vec::new();
    w_list(&mut o, &items);
    ret(o)
}

#[no_mangle]
pub extern "C" fn groups(p: i32, n: i32) -> i32 {
    let mut a = args(p, n);
    let r = re(&a.text());
    let s = a.text();
    let mut o = Vec::new();
    match r.captures(&s) {
        None => w_u32(&mut o, 0),
        Some(c) => {
            w_u32(&mut o, 1);
            for g in c.iter() {
                w_u32(&mut o, 1); // cons
                match g {
                    Some(m) => {
                        w_u32(&mut o, 1);
                        w_text(&mut o, m.as_str());
                    }
                    None => w_u32(&mut o, 0),
                }
            }
            w_u32(&mut o, 0); // nil
        }
    }
    ret(o)
}

#[no_mangle]
pub extern "C" fn named_groups(p: i32, n: i32) -> i32 {
    let mut a = args(p, n);
    let r = re(&a.text());
    let s = a.text();
    let mut o = Vec::new();
    match r.captures(&s) {
        None => w_u32(&mut o, 0),
        Some(c) => {
            w_u32(&mut o, 1);
            let mut items: Vec<(&str, &str)> = r
                .capture_names()
                .flatten()
                .filter_map(|name| c.name(name).map(|m| (name, m.as_str())))
                .collect();
            items.sort();
            for (name, v) in items {
                w_u32(&mut o, 1); // cons
                w_u32(&mut o, 0); // pair
                w_text(&mut o, name);
                w_text(&mut o, v);
            }
            w_u32(&mut o, 0); // nil
        }
    }
    ret(o)
}

#[no_mangle]
pub extern "C" fn replace(p: i32, n: i32) -> i32 {
    let mut a = args(p, n);
    let r = re(&a.text());
    let rep = a.text();
    let s = a.text();
    let mut o = Vec::new();
    w_text(&mut o, &r.replace_all(&s, rep.as_str()));
    ret(o)
}

#[no_mangle]
pub extern "C" fn split(p: i32, n: i32) -> i32 {
    let mut a = args(p, n);
    let r = re(&a.text());
    let s = a.text();
    let items: Vec<&str> = r.split(&s).collect();
    let mut o = Vec::new();
    w_list(&mut o, &items);
    ret(o)
}
