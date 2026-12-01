"""字句解析 (仕様 2 章)。"""
import re
from dataclasses import dataclass

from .errors import Pos, SyntaxErr

SYMBOLS = "\\:,()"
NUM_RE = re.compile(r"~?[0-9]+(\.[0-9]+)?")


@dataclass
class Token:
    kind: str   # 'sym' 'name' 'int' 'float' 'str' 'eof'
    value: object
    pos: Pos


def _is_delim(text, i):
    c = text[i]
    return c.isspace() or c in SYMBOLS or c == '"' or text.startswith(";;", i)


def tokenize(src):
    text = src.text
    n = len(text)
    i = 0
    toks = []
    while i < n:
        c = text[i]
        if c.isspace():
            i += 1
            continue
        if text.startswith(";;", i):
            j = text.find("\n", i)
            i = n if j < 0 else j
            continue
        pos = Pos(src, i)
        if c in SYMBOLS:
            toks.append(Token("sym", c, pos))
            i += 1
            continue
        if c == '"':
            i, s = _read_string(src, i)
            toks.append(Token("str", s, pos))
            continue
        j = i
        while j < n and not _is_delim(text, j):
            j += 1
        word = text[i:j]
        if c.isdigit() or (c == "~" and len(word) > 1 and word[1].isdigit()):
            if not NUM_RE.fullmatch(word):
                raise SyntaxErr(f"数値リテラル `{word}` の形式が正しくありません", pos)
            neg = word.startswith("~")
            body = word[1:] if neg else word
            if "." in body:
                v = float(body)
                toks.append(Token("float", -v if neg else v, pos))
            else:
                v = int(body)
                toks.append(Token("int", -v if neg else v, pos))
        else:
            toks.append(Token("name", word, pos))
        i = j
    toks.append(Token("eof", None, Pos(src, n)))
    return toks


_ESC = {"n": "\n", "t": "\t", '"': '"', "\\": "\\"}


def _read_string(src, start):
    text = src.text
    i = start + 1
    out = []
    while True:
        if i >= len(text):
            raise SyntaxErr("文字列リテラルが閉じていません", Pos(src, start))
        c = text[i]
        if c == '"':
            return i + 1, "".join(out)
        if c == "\\":
            e = text[i + 1] if i + 1 < len(text) else ""
            if e in _ESC:
                out.append(_ESC[e])
                i += 2
                continue
            if e == "u" and text.startswith("{", i + 2):
                k = text.find("}", i + 3)
                hexs = text[i + 3:k] if k > 0 else ""
                if k > 0 and re.fullmatch(r"[0-9A-Fa-f]{1,6}", hexs) and int(hexs, 16) <= 0x10FFFF:
                    out.append(chr(int(hexs, 16)))
                    i = k + 1
                    continue
            raise SyntaxErr("不正なエスケープです (使えるのは \\n \\t \\\" \\\\ \\u{XXXX})", Pos(src, i))
        out.append(c)
        i += 1
