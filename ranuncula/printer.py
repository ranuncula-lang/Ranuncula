"""最後の式の値を、型にもとづいて表示する。

直和型の値は関数 (Scott 符号化) なので、アームとして「どの場合が選ばれたか」を
記録する関数を渡して中身を取り出す。コンストラクタの名前は仕様上 Sum に現れないため、
トップレベルのラムダ定義を試しに呼び、各場合をそのまま作る定義を探して名前とする。
"""
from .checker import ARRAY, FLOAT, INT, TEXT, TYPE
from .prims import float_text
from .runtime import GLOBALS, Prim, apply, force, ready
from .types import TCon, TFun, prune, subst_params


class Hit:
    __slots__ = ("j", "ths")

    def __init__(self, j, ths):
        self.j = j
        self.ths = ths


def arms_for(decl):
    arms = []
    for j, fields in enumerate(decl.ctors):
        if not fields:
            arms.append(ready(Hit(j, ())))
        else:
            arms.append(ready(Prim(f"<arm {j}>", len(fields), (lambda j: lambda *ths: Hit(j, ths))(j))))
    return arms


def quote(s):
    out = []
    for ch in s:
        if ch == '"':
            out.append('\\"')
        elif ch == "\\":
            out.append("\\\\")
        elif ch == "\n":
            out.append("\\n")
        elif ch == "\t":
            out.append("\\t")
        elif ord(ch) < 0x20 or ord(ch) == 0x7F:
            out.append(f"\\u{{{ord(ch):X}}}")
        else:
            out.append(ch)
    return '"' + "".join(out) + '"'


def is_listlike(d):
    cs = d.ctors
    return (len(cs) == 2 and not cs[0] and len(cs[1]) == 2
            and type(cs[1][1]) is TCon and cs[1][1].decl is d)


class Printer:
    def __init__(self, checker):
        self.ck = checker
        self.cache = {}

    def ctor_names(self, decl):
        if decl in self.cache:
            return self.cache[decl]
        names = [None] * len(decl.ctors)
        for gd in self.ck.printable:
            if not gd.is_lambda:
                continue
            for k, fields in enumerate(decl.ctors):
                if names[k] is not None:
                    continue
                r = prune(gd.scheme.type)
                ok = True
                for _ in fields:
                    if type(r) is not TFun:
                        ok = False
                        break
                    r = prune(r.b)
                if ok and type(r) is TCon and r.decl is decl and self.probe(gd, k, len(fields), decl):
                    names[k] = gd.name
        self.cache[decl] = names
        return names

    @staticmethod
    def probe(gd, k, m, decl):
        try:
            v = force(GLOBALS[gd.slot])
            dummies = [object() for _ in range(m)]
            res = apply(v, [ready(d) for d in dummies] + arms_for(decl))
            return (type(res) is Hit and res.j == k and len(res.ths) == m
                    and all(force(th) is d for th, d in zip(res.ths, dummies)))
        except (Exception, RecursionError):
            return False

    def select(self, th, decl):
        res = apply(force(th), arms_for(decl))
        if type(res) is not Hit:
            raise RuntimeError("直和型の値がアームを呼びませんでした")
        return res

    def show(self, th, t, nested=False):
        t = prune(t)
        if type(t) is TFun:
            return "<関数>"
        if type(t) is not TCon:
            return self.show_dynamic(force(th))
        d = t.decl
        if d is INT:
            x = force(th)
            return f"~{-x}" if x < 0 else str(x)
        if d is FLOAT:
            return float_text(th)
        if d is TEXT:
            return quote(force(th))
        if d is ARRAY:
            return "#[" + " ".join(self.show(x, t.args[0], True) for x in force(th).items) + "]"
        if d is TYPE:
            return "<型>"
        if d.kind != "sum":
            return "<?>"
        if is_listlike(d):
            elem_t = subst_params(d.ctors[1][0], t.args)
            elems = []
            while True:
                res = self.select(th, d)
                if res.j == 0:
                    break
                elems.append(self.show(res.ths[0], elem_t, True))
                th = res.ths[1]
            return "[" + " ".join(elems) + "]"
        res = self.select(th, d)
        name = self.ctor_names(d)[res.j] or f"<{d.name} の{res.j + 1}番目>"
        fts = [subst_params(f, t.args) for f in d.ctors[res.j]]
        if not fts:
            return name
        s = name + " " + " ".join(self.show(x, ft, True) for x, ft in zip(res.ths, fts))
        return f"({s})" if nested else s

    @staticmethod
    def show_dynamic(v):
        if isinstance(v, bool):
            return "<?>"
        if isinstance(v, int):
            return f"~{-v}" if v < 0 else str(v)
        if isinstance(v, float):
            return float_text(ready(v))
        if isinstance(v, str):
            return quote(v)
        return "<?>"
