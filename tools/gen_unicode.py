"""Generate the Unicode 18.0 data (src/unicode_data.ml).
Used for grapheme cluster boundaries (reference "Grapheme clusters") and the invisible characters of the lexical rules (reference "Invisible characters").

Input: the extracted directory (package/) of the npm package @unicode/unicode-18.0.0.

    npm pack @unicode/unicode-18.0.0
    tar xzf unicode-unicode-18.0.0-*.tgz
    curl -O https://www.unicode.org/Public/18.0.0/ucd/EastAsianWidth.txt
    python3 -I tools/gen_unicode.py <extracted>/package EastAsianWidth.txt > src/unicode_data.ml

East_Asian_Width is not in the npm package, so it is read from Unicode's EastAsianWidth.txt (used for column widths in rana fmt).

The package's code is not run; only the encoded strings of ranges.mjs are read and decoded.
With `--check`, the decoded ranges are compared with the ranges of regex.mjs (BMP part) and only the result is printed.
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
# invisible characters: union of general categories Cc Cf Zs Zl Zp and Default_Ignorable_Code_Point (reference "Invisible characters")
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
    """list of closed ranges (first, last)."""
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


def mapping(pkg, prop):
    """simple case mapping (code point -> code point). The data is brotli-compressed base64"""
    import base64
    import brotli  # pip install brotli
    with open(f"{pkg}/{prop}/code-points.mjs", encoding="utf-8") as f:
        text = f.read()
    enc = re.search(r"Buffer\.from\('([^']*)'", text).group(1)
    data = brotli.decompress(base64.b64decode(enc)).decode("ascii")
    d = decode_deltas(data)
    unzig = lambda v: (v >> 1) ^ -(v & 1)
    out, frm, i = {}, 0, 0
    while i < len(d):
        frm += unzig(d[i]); i += 1
        count = d[i]; i += 1
        cp = frm
        if count == 0:
            cp += unzig(d[i]); i += 1
            out[frm] = cp
        else:
            cps = []
            for _ in range(count):
                cp += unzig(d[i]); i += 1
                cps.append(cp)
            if len(cps) == 1:
                out[frm] = cps[0]
    return out


def emit_mapping(name, m):
    print(f"let {name} = [|")
    for a in sorted(m):
        print(f"  0x{a:X}; 0x{m[a]:X};")
    print("|]\n")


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
        print(f"{prop}: {len(mine)} ranges, BMP matches regex.mjs: {bmp == regex_bmp(pkg, prop)}")


def emit(name, rs):
    print(f"let {name} = [|")
    for a, b in sorted(rs):
        print(f"  0x{a:X}; 0x{b:X};")
    print("|]\n")


def east_asian_wide(path):
    """W and F ranges of EastAsianWidth.txt (rana fmt counts characters in these ranges as width 2)"""
    rs = []
    with open(path, encoding="utf-8") as f:
        for line in f:
            line = line.split("#", 1)[0].strip()
            if not line:
                continue
            cps, prop = [x.strip() for x in line.split(";")]
            if prop not in ("W", "F"):
                continue
            a, _, b = cps.partition("..")
            rs.append((int(a, 16), int(b or a, 16)))
    return merge(rs)


def main():
    if len(sys.argv) == 3 and sys.argv[1] == "--check":
        check(sys.argv[2])
        return
    pkg = sys.argv[1]
    print("(* Generated file: built by tools/gen_unicode.py from the Unicode 18.0 data. Do not edit by hand.")
    print("   Each array holds closed ranges [first; last] sorted ascending *)\n")
    print('let unicode_version = "18.0.0"\n')
    for prop in PROPS:
        group, name = prop.split("/")
        prefix = {"Grapheme_Cluster_Break": "gcb_", "Indic_Conjunct_Break": "incb_", "Binary_Property": ""}[group]
        emit(prefix + name.lower(), ranges(pkg, prop))
    print("(* invisible characters: union of general categories Cc Cf Zs Zl Zp and Default_Ignorable_Code_Point *)")
    emit("invisible", merge([r for prop in INVISIBLE for r in ranges(pkg, prop)]))
    print("(* simple case mapping (Simple_Case_Mapping): [from; to] pairs sorted by code point *)")
    emit_mapping("upper_map", mapping(pkg, "Simple_Case_Mapping/Uppercase"))
    emit_mapping("lower_map", mapping(pkg, "Simple_Case_Mapping/Lowercase"))
    print("(* characters whose East_Asian_Width is W (Wide) or F (Fullwidth). rana fmt counts their column width as 2 *)")
    emit("east_asian_wide", east_asian_wide(sys.argv[2]))


if __name__ == "__main__":
    main()
