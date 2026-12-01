"""処理系の private API (組み込み関数)。

型は Ranuncula の型の式で書き、使われた時点の型の環境で解釈する
(Bool や Maybe はプレリュードで定義される)。
直和型の値は Scott 符号化なので、Python 側でもアームを選ぶ関数として作る。
"""
import math

from .runtime import Prim, force, apply, ready

MASK = (1 << 64) - 1


def wrap(x):
    """64bit 2の補数で折り返す。"""
    x &= MASK
    return x - (1 << 64) if x >> 63 else x


# ---- 直和型の値 ---------------------------------------------------------
TRUE = Prim("true", 2, lambda a, b: force(a))
FALSE = Prim("false", 2, lambda a, b: force(b))
NONE = Prim("none", 2, lambda n, s: force(n))


def boolean(b):
    return TRUE if b else FALSE


def some(th):
    return Prim("some", 2, lambda n, s: apply(force(s), [th]))


# ---- Int ----------------------------------------------------------------
def int_div(a, b):
    a, b = force(a), force(b)
    if b == 0:
        return 0
    r = a % abs(b)
    return wrap((a - r) // b)


def int_mod(a, b):
    a, b = force(a), force(b)
    if b == 0:
        return 0
    return a % abs(b)


def int_pow(a, b):
    a, b = force(a), force(b)
    if b < 0:
        return 0
    return wrap(pow(a, b, 1 << 64))


def float_to_int(a):
    x = force(a)
    if math.isnan(x):
        return 0
    if math.isinf(x):
        return (1 << 63) - 1 if x > 0 else -(1 << 63)
    return wrap(int(x))


# ---- Float --------------------------------------------------------------
def float_div(a, b):
    a, b = force(a), force(b)
    if b == 0.0:
        if a == 0.0 or math.isnan(a):
            return math.nan
        return math.copysign(math.inf, a) * math.copysign(1.0, b)
    return a / b


def float_mod(a, b):
    a, b = force(a), force(b)
    if b == 0.0 or math.isnan(a) or math.isnan(b) or math.isinf(a):
        return math.nan
    m = abs(b)
    return a - m * math.floor(a / m)


def float_pow(a, b):
    a, b = force(a), force(b)
    try:
        return math.pow(a, b)
    except OverflowError:
        odd = b == int(b) and int(b) % 2 == 1
        return -math.inf if (a < 0 and odd) else math.inf
    except ValueError:
        if a == 0.0 and b < 0:
            return math.inf
        return math.nan


def float_text(a):
    x = force(a)
    if math.isnan(x):
        return "nan"
    if math.isinf(x):
        return "inf" if x > 0 else "~inf"
    return ("~" + repr(-x)) if x < 0 or (x == 0 and math.copysign(1, x) < 0) else repr(x)


def int_text(a):
    x = force(a)
    return f"~{-x}" if x < 0 else str(x)


# ---- Array (タプルによる素朴な実装。要素はサンク) ----------------------------
class Array:
    __slots__ = ("items",)

    def __init__(self, items):
        self.items = items


def array_get(arr, i):
    items, i = force(arr).items, force(i)
    return some(items[i]) if 0 <= i < len(items) else NONE


def array_set(arr, i, x):
    items, i = force(arr).items, force(i)
    if not 0 <= i < len(items):
        return Array(items)
    return Array(items[:i] + (x,) + items[i + 1:])


def _bin(f):
    return lambda a, b: f(force(a), force(b))


def _cmp(f):
    return lambda a, b: boolean(f(force(a), force(b)))


# 名前: (型, 引数の数, 実装)。引数の数 0 は定数。
PRIMS = {
    "int.add": ("-> Int Int Int", 2, _bin(lambda a, b: wrap(a + b))),
    "int.sub": ("-> Int Int Int", 2, _bin(lambda a, b: wrap(a - b))),
    "int.mul": ("-> Int Int Int", 2, _bin(lambda a, b: wrap(a * b))),
    "int.div": ("-> Int Int Int", 2, int_div),
    "int.mod": ("-> Int Int Int", 2, int_mod),
    "int.pow": ("-> Int Int Int", 2, int_pow),
    "int.neg": ("-> Int Int", 1, lambda a: wrap(-force(a))),
    "int.eq": ("-> Int Int Bool", 2, _cmp(lambda a, b: a == b)),
    "int.lt": ("-> Int Int Bool", 2, _cmp(lambda a, b: a < b)),
    "int.gt": ("-> Int Int Bool", 2, _cmp(lambda a, b: a > b)),
    "int.le": ("-> Int Int Bool", 2, _cmp(lambda a, b: a <= b)),
    "int.ge": ("-> Int Int Bool", 2, _cmp(lambda a, b: a >= b)),
    "int.to-text": ("-> Int Text", 1, int_text),
    "int.to-float": ("-> Int Float", 1, lambda a: float(force(a))),

    "float.add": ("-> Float Float Float", 2, _bin(lambda a, b: a + b)),
    "float.sub": ("-> Float Float Float", 2, _bin(lambda a, b: a - b)),
    "float.mul": ("-> Float Float Float", 2, _bin(lambda a, b: a * b)),
    "float.div": ("-> Float Float Float", 2, float_div),
    "float.mod": ("-> Float Float Float", 2, float_mod),
    "float.pow": ("-> Float Float Float", 2, float_pow),
    "float.neg": ("-> Float Float", 1, lambda a: -force(a)),
    "float.eq": ("-> Float Float Bool", 2, _cmp(lambda a, b: a == b)),
    "float.lt": ("-> Float Float Bool", 2, _cmp(lambda a, b: a < b)),
    "float.gt": ("-> Float Float Bool", 2, _cmp(lambda a, b: a > b)),
    "float.le": ("-> Float Float Bool", 2, _cmp(lambda a, b: a <= b)),
    "float.ge": ("-> Float Float Bool", 2, _cmp(lambda a, b: a >= b)),
    "float.to-text": ("-> Float Text", 1, float_text),
    "float.to-int": ("-> Float Int", 1, float_to_int),
    "float.nan": ("Float", 0, math.nan),
    "float.inf": ("Float", 0, math.inf),

    "text.concat": ("-> Text Text Text", 2, _bin(lambda a, b: a + b)),
    "text.length": ("-> Text Int", 1, lambda a: len(force(a))),
    "text.eq": ("-> Text Text Bool", 2, _cmp(lambda a, b: a == b)),
    "text.lt": ("-> Text Text Bool", 2, _cmp(lambda a, b: a < b)),
    "text.gt": ("-> Text Text Bool", 2, _cmp(lambda a, b: a > b)),
    "text.le": ("-> Text Text Bool", 2, _cmp(lambda a, b: a <= b)),
    "text.ge": ("-> Text Text Bool", 2, _cmp(lambda a, b: a >= b)),

    "array.empty": ("Array a", 0, Array(())),
    "array.push": ("-> (Array a) a (Array a)", 2, lambda arr, x: Array(force(arr).items + (x,))),
    "array.get": ("-> (Array a) Int (Maybe a)", 2, array_get),
    "array.set": ("-> (Array a) Int a (Array a)", 3, array_set),
    "array.length": ("-> (Array a) Int", 1, lambda arr: len(force(arr).items)),
}


def prim_value(name):
    sig, arity, impl = PRIMS[name]
    return impl if arity == 0 else Prim(name, arity, impl)


__all__ = ["PRIMS", "prim_value", "Array", "ready"]
