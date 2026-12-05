"""Unicode 18.0 のデータ (src/unicode_data.ml) を生成する。
書記素クラスタの区切り (仕様「書記素クラスタ」) と、字句規則の見えない文字 (仕様「見えない文字」) に使う。

入力: npm パッケージ @unicode/unicode-18.0.0 を展開したディレクトリ (package/)。

    npm pack @unicode/unicode-18.0.0
    tar xzf unicode-unicode-18.0.0-*.tgz
    python3 -I tools/gen_unicode.py <展開先>/package > src/unicode_data.ml

パッケージのコードは実行せず、ranges.mjs の符号化された文字列だけを読んで復号する。
`--check` を付けると、復号した範囲を regex.mjs の範囲 (BMP 部分) と照合して結果だけを表示する。
"""
import re
import sys

B64 = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
DEC = {c: i for i, c in enumerate(B64)}

GCB = ["CR", "LF", "Control", "Extend", "ZWJ", "Regional_Indicator", "Prepend",
       "SpacingMark", "L", "V", "T", "LV", "LVT"]
INCB = ["Consonant", "Extend", "Linker"]
PROPS = (["Grapheme_Cluster_Break/" + p for p in GCB]
         + ["Indic_Conjunct_Break/" + p for p in INCB]
         + ["Binary_Property/Extended_Pictographic", "Binary_Property/Emoji"])
# 見えない文字: 一般カテゴリ Cc Cf Zs Zl Zp と Default_Ignorable_Code_Point の和 (仕様「見えない文字」)
INVISIBLE = ["General_Category/Control", "General_Category/Format", "General_Category/Space_Separator",
             "General_Category/Line_Separator", "General_Category/Paragraph_Separator",
             "Binary_Property/Default_Ignorable_Code_Point"]


def decode_deltas(s):
    out, i = [], 0
    while i < len(s):
        x = DEC[s[i]]
        i += 1
        tag = x & 56
        if tag in (32, 40):
            x = ((x & 15) << 6) | DEC[s[i]]
            i += 1
        elif tag == 48:
            x = ((x & 7) << 12) | (DEC[s[i]] << 6) | DEC[s[i + 1]]
            i += 2
        elif tag == 56:
            x = ((x & 7) << 18) | (DEC[s[i]] << 12) | (DEC[s[i + 1]] << 6) | DEC[s[i + 2]]
            i += 3
        out.append(x)
    return out


def ranges(pkg, prop):
    """閉区間 (先頭, 末尾) の並び。"""
    with open(f"{pkg}/{prop}/ranges.mjs", encoding="utf-8") as f:
        text = f.read()
    enc = re.search(r"decodeRanges\('([^']*)'\)", text).group(1)
    d = decode_deltas(enc)
    out, end = [], -1
    for i in range(1, len(d), 2):
        begin = end + 1 + d[i - 1]
        end = begin + 1 + d[i]
        out.append((begin, end - 1))
    return out


def regex_bmp(pkg, prop):
    with open(f"{pkg}/{prop}/regex.mjs", encoding="utf-8") as f:
        txt = f.read()
    cps = set()
    for m in re.finditer(r"\\u([0-9A-Fa-f]{4})(?:-\\u([0-9A-Fa-f]{4}))?", txt):
        a = int(m.group(1), 16)
        b = int(m.group(2), 16) if m.group(2) else a
        cps.update(range(a, b + 1))
    return {c for c in cps if not 0xD800 <= c <= 0xDFFF}


def merge(rs):
    out = []
    for a, b in sorted(rs):
        if out and a <= out[-1][1] + 1:
            out[-1] = (out[-1][0], max(out[-1][1], b))
        else:
            out.append((a, b))
    return out


def check(pkg):
    for prop in PROPS + INVISIBLE:
        mine = {c for a, b in ranges(pkg, prop) for c in range(a, b + 1)}
        bmp = {c for c in mine if c < 0x10000}
        print(f"{prop}: {len(mine)} 個, BMP が regex.mjs と一致: {bmp == regex_bmp(pkg, prop)}")


def emit(name, rs):
    print(f"let {name} = [|")
    for a, b in sorted(rs):
        print(f"  0x{a:X}; 0x{b:X};")
    print("|]\n")


def main():
    if len(sys.argv) == 3 and sys.argv[1] == "--check":
        check(sys.argv[2])
        return
    pkg = sys.argv[1]
    print("(* 生成ファイル: tools/gen_unicode.py で Unicode 18.0 のデータから作る。手で編集しない。")
    print("   各配列は閉区間 [先頭; 末尾] を昇順に並べたもの *)\n")
    print('let unicode_version = "18.0.0"\n')
    for prop in PROPS:
        group, name = prop.split("/")
        prefix = {"Grapheme_Cluster_Break": "gcb_", "Indic_Conjunct_Break": "incb_", "Binary_Property": ""}[group]
        emit(prefix + name.lower(), ranges(pkg, prop))
    print("(* 見えない文字: 一般カテゴリ Cc Cf Zs Zl Zp と Default_Ignorable_Code_Point の和 *)")
    emit("invisible", merge([r for prop in INVISIBLE for r in ranges(pkg, prop)]))


if __name__ == "__main__":
    main()
