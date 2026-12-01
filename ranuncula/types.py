"""型の表現と単一化。

直和型は名前付きの型 (TCon) として持ち、関数型と単一化するときだけ
Scott 符号化の形 (-> arm1 arm2 ... r) に1段展開する。r は展開ごとに新しい型変数。
"""
GENERIC = 10 ** 9   # 一般化済みの型変数のレベル


class Type:
    pass


class TVar(Type):
    __slots__ = ("id", "ref", "level", "hint")
    _n = 0

    def __init__(self, level, hint=None):
        TVar._n += 1
        self.id = TVar._n
        self.ref = None
        self.level = level
        self.hint = hint


class TRigid(Type):
    """注釈の型変数を検査中に固定したもの (skolem)。"""
    __slots__ = ("name", "id")
    _n = 0

    def __init__(self, name):
        TRigid._n += 1
        self.id = TRigid._n
        self.name = name


class TCon(Type):
    __slots__ = ("decl", "args")

    def __init__(self, decl, args):
        self.decl = decl
        self.args = args


class TFun(Type):
    __slots__ = ("a", "b")

    def __init__(self, a, b):
        self.a = a
        self.b = b


class TParam(Type):
    """型の定義の中の %n (0 始まり)。"""
    __slots__ = ("i",)

    def __init__(self, i):
        self.i = i


class TypeDecl:
    def __init__(self, name, arity, kind, ctors=None):
        self.name = name
        self.arity = arity
        self.kind = kind          # 'prim' | 'sum'
        self.ctors = ctors or []  # sum: 各コンストラクタのフィールド型 (TParam を含む)


class AliasDecl:
    def __init__(self, name, arity, template):
        self.name = name
        self.arity = arity
        self.template = template


class Scheme:
    """GENERIC レベルの型変数を量化した型と、辞書として受け取る制約の並び。"""

    def __init__(self, type, constraints=None):
        self.type = type
        self.constraints = constraints or []   # [(Group, Type)]


class UnifyError(Exception):
    pass


def prune(t):
    while type(t) is TVar and t.ref is not None:
        t = t.ref
    return t


def fun_chain(params, res):
    for p in reversed(params):
        res = TFun(p, res)
    return res


def subst_params(t, args):
    t = prune(t)
    if type(t) is TParam:
        return args[t.i]
    if type(t) is TCon:
        return TCon(t.decl, [subst_params(a, args) for a in t.args])
    if type(t) is TFun:
        return TFun(subst_params(t.a, args), subst_params(t.b, args))
    return t


def unfold(t, level):
    r = TVar(level, "r")
    arms = [fun_chain([subst_params(f, t.args) for f in fields], r) for fields in t.decl.ctors]
    return fun_chain(arms, r)


class Unifier:
    def __init__(self):
        self.trail = []
        self.level = 0   # 展開で作る型変数のレベル

    def mark(self):
        return len(self.trail)

    def rollback(self, m):
        while len(self.trail) > m:
            kind, v, old = self.trail.pop()
            if kind == "ref":
                v.ref = None
            else:
                v.level = old

    def unify(self, a, b):
        a = prune(a)
        b = prune(b)
        if a is b:
            return
        ta, tb = type(a), type(b)
        if ta is TVar:
            return self._bind(a, b)
        if tb is TVar:
            return self._bind(b, a)
        if ta is TFun and tb is TFun:
            self.unify(a.a, b.a)
            self.unify(a.b, b.b)
            return
        if ta is TCon and tb is TCon:
            if a.decl is not b.decl:
                raise UnifyError()
            for x, y in zip(a.args, b.args):
                self.unify(x, y)
            return
        if ta is TCon and tb is TFun and a.decl.kind == "sum":
            return self.unify(unfold(a, self.level), b)
        if tb is TCon and ta is TFun and b.decl.kind == "sum":
            return self.unify(a, unfold(b, self.level))
        raise UnifyError()

    def _bind(self, v, t):
        self._occurs_adjust(v, t)
        self.trail.append(("ref", v, None))
        v.ref = t

    def _occurs_adjust(self, v, t):
        t = prune(t)
        tt = type(t)
        if tt is TVar:
            if t is v:
                raise UnifyError("occurs")
            if t.level > v.level:
                self.trail.append(("level", t, t.level))
                t.level = v.level
        elif tt is TFun:
            self._occurs_adjust(v, t.a)
            self._occurs_adjust(v, t.b)
        elif tt is TCon:
            for a in t.args:
                self._occurs_adjust(v, a)


def free_vars(t, out=None):
    """未束縛の型変数を出現順に返す。"""
    if out is None:
        out = []
    t = prune(t)
    if type(t) is TVar:
        if t not in out:
            out.append(t)
    elif type(t) is TFun:
        free_vars(t.a, out)
        free_vars(t.b, out)
    elif type(t) is TCon:
        for a in t.args:
            free_vars(a, out)
    return out


def rigids(t, out=None):
    if out is None:
        out = []
    t = prune(t)
    if type(t) is TRigid:
        if t not in out:
            out.append(t)
    elif type(t) is TFun:
        rigids(t.a, out)
        rigids(t.b, out)
    elif type(t) is TCon:
        for a in t.args:
            rigids(a, out)
    return out


def copy_type(t, fn):
    """fn(t) が None でなければ置き換える。構造を再帰的にコピーする。"""
    t = prune(t)
    r = fn(t)
    if r is not None:
        return r
    if type(t) is TFun:
        return TFun(copy_type(t.a, fn), copy_type(t.b, fn))
    if type(t) is TCon:
        return TCon(t.decl, [copy_type(a, fn) for a in t.args])
    return t


def instantiate(scheme, level):
    """量化された型変数を新しい型変数に置き換える。(type, constraints, mapping) を返す。"""
    mapping = {}

    def fn(t):
        if type(t) is TVar and t.level == GENERIC:
            if t not in mapping:
                mapping[t] = TVar(level, t.hint)
            return mapping[t]
        return None

    ty = copy_type(scheme.type, fn)
    cons = [(g, copy_type(ct, fn)) for g, ct in scheme.constraints]
    return ty, cons, mapping


def generalize(t, level):
    for v in free_vars(t):
        if v.level > level:
            v.level = GENERIC


def lower_levels(t, level):
    for v in free_vars(t):
        if v.level > level:
            v.level = level


def alpha_eq(a, b, m=None):
    """型変数の名前の付け替えを除いて等しいか。"""
    if m is None:
        m = {}
    a, b = prune(a), prune(b)
    if type(a) is TVar and type(b) is TVar:
        if a in m:
            return m[a] is b
        if b in m.values():
            return False
        m[a] = b
        return True
    if type(a) is not type(b):
        return False
    if type(a) is TFun:
        return alpha_eq(a.a, b.a, m) and alpha_eq(a.b, b.b, m)
    if type(a) is TCon:
        return a.decl is b.decl and all(alpha_eq(x, y, m) for x, y in zip(a.args, b.args))
    return a is b


def same_type(a, b):
    a, b = prune(a), prune(b)
    if a is b:
        return True
    if type(a) is not type(b):
        return False
    if type(a) is TFun:
        return same_type(a.a, b.a) and same_type(a.b, b.b)
    if type(a) is TCon:
        return a.decl is b.decl and all(same_type(x, y) for x, y in zip(a.args, b.args))
    return False


def show_type(t, names=None):
    """型を Ranuncula の構文で表示する。"""
    if names is None:
        names = {}

    def name_of(v):
        if v.id not in names:
            used = set(names.values())
            h = v.hint
            if h and h.isalpha() and h[0].islower() and h not in used:
                cand = h
            else:
                k = 0
                while True:
                    cand = "abcdefghijklmnopqrstuvwxyz"[k % 26] + (str(k // 26) if k >= 26 else "")
                    if cand not in used:
                        break
                    k += 1
            names[v.id] = cand
        return names[v.id]

    def go(t, nested):
        t = prune(t)
        tt = type(t)
        if tt is TVar:
            return name_of(t)
        if tt is TRigid:
            return t.name
        if tt is TParam:
            return f"%{t.i + 1}"
        if tt is TCon:
            if not t.args:
                return t.decl.name
            s = t.decl.name + " " + " ".join(go(a, True) for a in t.args)
            return f"({s})" if nested else s
        if tt is TFun:
            parts = []
            while type(t) is TFun:
                parts.append(go(t.a, True))
                t = prune(t.b)
            parts.append(go(t, True))
            s = "-> " + " ".join(parts)
            return f"({s})" if nested else s
        return "?"

    return go(t, False)
