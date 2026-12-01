"""構文解析 (仕様 3 章)。

    expr    = binding , expr | apply
    binding = \\ type... | name : expr
    apply   = atom atom...
    atom    = name | number | string | ( expr )

`,` は「まだ `,` を受け取っていない束縛のうち一番内側のもの」が受け取る。
再帰下降で束縛の右辺を先に解析すると、この規則がそのまま実現できる。
"""
from dataclasses import dataclass

from .errors import SyntaxErr
from .lexer import tokenize


@dataclass
class Var:
    name: str
    pos: object


@dataclass
class Num:
    value: object
    is_float: bool
    pos: object


@dataclass
class Str:
    value: str
    pos: object


@dataclass
class App:
    fn: object
    args: list
    pos: object


@dataclass
class Lam:
    types: list
    body: object
    pos: object


@dataclass
class Bind:
    name: str
    rhs: object
    body: object
    pos: object


def first_name(e):
    """式の先頭トークンが名前ならその名前 (括弧は読み飛ばす)。"""
    while True:
        if isinstance(e, Var):
            return e.name
        if isinstance(e, App):
            e = e.fn
            continue
        if isinstance(e, Bind):
            return e.name
        return None


class Parser:
    def __init__(self, toks):
        self.toks = toks
        self.i = 0

    def peek(self, k=0):
        return self.toks[min(self.i + k, len(self.toks) - 1)]

    def next(self):
        t = self.toks[self.i]
        self.i += 1
        return t

    def is_sym(self, t, s):
        return t.kind == "sym" and t.value == s

    def parse_program(self):
        e = self.parse_expr()
        t = self.peek()
        if self.is_sym(t, ","):
            raise SyntaxErr("`,` の左に束縛以外の式があります", t.pos)
        if t.kind != "eof":
            raise SyntaxErr(f"予期しないトークン `{t.value}` です", t.pos)
        return e

    def parse_expr(self):
        t = self.peek()
        if self.is_sym(t, "\\"):
            self.next()
            types = []
            while not self.is_sym(self.peek(), ","):
                if self.peek().kind == "eof":
                    raise SyntaxErr("`\\` に対応する `,` がありません", t.pos)
                types.append(self.parse_atom())
            if not types:
                raise SyntaxErr("`\\` の後ろに引数の型が1つもありません", t.pos)
            self.next()
            return Lam(types, self.parse_expr(), t.pos)
        if t.kind == "name" and self.is_sym(self.peek(1), ":"):
            self.next()
            self.next()
            rhs = self.parse_expr()
            c = self.peek()
            if not self.is_sym(c, ","):
                raise SyntaxErr(f"束縛 `{t.value} :` に対応する `,` がありません", c.pos)
            self.next()
            return Bind(t.value, rhs, self.parse_expr(), t.pos)
        return self.parse_apply()

    def _atom_start(self, t):
        return t.kind in ("name", "int", "float", "str") or self.is_sym(t, "(")

    def parse_apply(self):
        head = self.parse_atom()
        args = []
        while self._atom_start(self.peek()):
            if self.peek().kind == "name" and self.is_sym(self.peek(1), ":"):
                raise SyntaxErr("関数適用の途中に束縛 `名前 :` は置けません", self.peek().pos)
            args.append(self.parse_atom())
        return App(head, args, head.pos) if args else head

    def parse_atom(self):
        t = self.next()
        if t.kind == "name":
            return Var(t.value, t.pos)
        if t.kind in ("int", "float"):
            return Num(t.value, t.kind == "float", t.pos)
        if t.kind == "str":
            return Str(t.value, t.pos)
        if self.is_sym(t, "("):
            e = self.parse_expr()
            c = self.next()
            if self.is_sym(c, ","):
                raise SyntaxErr("`,` の左に束縛以外の式があります", c.pos)
            if not self.is_sym(c, ")"):
                raise SyntaxErr("`)` が必要です", c.pos)
            return e
        if t.kind == "eof":
            raise SyntaxErr("式が途中で終わっています", t.pos)
        raise SyntaxErr(f"ここに `{t.value}` は置けません (式が必要です)", t.pos)


def parse(src):
    return Parser(tokenize(src)).parse_program()
