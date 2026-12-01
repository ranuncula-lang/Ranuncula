"""遅延評価 (call-by-need) の評価器。

引数はすべてサンクとして渡し、一度計算した値はサンクに保存して共有する。
末尾位置の関数適用はループで処理し、Python のスタックを消費しない。
"""
from . import core as C
from .errors import RuntimeErr


class Frame:
    __slots__ = ("vals", "parent")

    def __init__(self, vals, parent):
        self.vals = vals
        self.parent = parent


class Thunk:
    __slots__ = ("code", "env", "val", "state")   # state: 0 未評価, 1 評価中, 2 済み

    def __init__(self, code, env):
        self.code = code
        self.env = env
        self.val = None
        self.state = 0


def ready(v):
    t = Thunk(None, None)
    t.val = v
    t.state = 2
    return t


class Closure:
    __slots__ = ("lam", "env", "have")

    def __init__(self, lam, env, have):
        self.lam = lam
        self.env = env
        self.have = have


class Prim:
    """組み込み関数。fn はサンクを受け取り値を返す。"""
    __slots__ = ("name", "arity", "fn", "have")

    def __init__(self, name, arity, fn, have=()):
        self.name = name
        self.arity = arity
        self.fn = fn
        self.have = have


GLOBALS = []   # トップレベル定義のサンク (スロット番号で参照)


def force(t):
    if t.state == 2:
        return t.val
    if t.state == 1:
        raise RuntimeErr("値の計算が自分自身の結果を必要としています (無限ループ)")
    t.state = 1
    try:
        v = evaluate(t.code, t.env)
    except BaseException:
        t.state = 0
        raise
    t.val = v
    t.state = 2
    t.code = None
    t.env = None
    return v


def delay(code, env):
    while True:
        c = type(code)
        if c is C.Ref:
            f = env
            for _ in range(code.hops):
                f = f.parent
            return f.vals[code.i]
        if c is C.Global:
            return GLOBALS[code.slot]
        if c is C.Lit:
            if code.thunk is None:
                code.thunk = ready(code.value)
            return code.thunk
        if c is C.Placeholder:
            code = code.code
            continue
        return Thunk(code, env)


def _not_fn(f):
    return RuntimeErr(f"関数ではない値 `{f!r}` に引数を適用しようとしました")


def apply(f, args):
    """f に引数のサンク列を適用する (末尾呼び出しの最適化はしない版)。"""
    while args:
        tf = type(f)
        if tf is Closure:
            lam = f.lam
            need = lam.n - len(f.have)
            if len(args) < need:
                return Closure(lam, f.env, f.have + tuple(args))
            env = Frame(f.have + tuple(args[:need]), f.env)
            args = args[need:]
            f = evaluate(lam.body, env)
        elif tf is Prim:
            need = f.arity - len(f.have)
            if len(args) < need:
                return Prim(f.name, f.arity, f.fn, f.have + tuple(args))
            f = f.fn(*(f.have + tuple(args[:need])))
            args = args[need:]
        else:
            raise _not_fn(f)
    return f


def evaluate(code, env):
    while True:
        c = type(code)
        if c is C.Ref:
            f = env
            for _ in range(code.hops):
                f = f.parent
            return force(f.vals[code.i])
        if c is C.App:
            f = evaluate(code.fn, env)
            args = [delay(a, env) for a in code.args]
            tail = False
            while args:
                tf = type(f)
                if tf is Closure:
                    lam = f.lam
                    need = lam.n - len(f.have)
                    if len(args) < need:
                        return Closure(lam, f.env, f.have + tuple(args))
                    newenv = Frame(f.have + tuple(args[:need]), f.env)
                    args = args[need:]
                    if not args:
                        code, env, tail = lam.body, newenv, True
                        break
                    f = evaluate(lam.body, newenv)
                elif tf is Prim:
                    need = f.arity - len(f.have)
                    if len(args) < need:
                        return Prim(f.name, f.arity, f.fn, f.have + tuple(args))
                    f = f.fn(*(f.have + tuple(args[:need])))
                    args = args[need:]
                else:
                    raise _not_fn(f)
            if tail:
                continue
            return f
        if c is C.Global:
            return force(GLOBALS[code.slot])
        if c is C.Lit:
            return code.value
        if c is C.Lam:
            return Closure(code, env, ())
        if c is C.Bind:
            fr = Frame([None], env)
            fr.vals[0] = Thunk(code.rhs, fr)
            env = fr
            code = code.body
            continue
        if c is C.Placeholder:
            code = code.code
            continue
        if c is C.Enter:
            env = Frame((), None)
            code = code.body
            continue
        raise RuntimeErr(f"内部エラー: 不明なコード {code!r}")


def load_globals(codes):
    GLOBALS.clear()
    for code in codes:
        GLOBALS.append(Thunk(code, None))
