"""型検査後の中間表現 (評価器が直接実行する)。

変数は名前ではなく「何枠外側のフレームの何番目か」(Ref) で参照する。
フレームはラムダの引数、`:` の束縛、トップレベル定義の辞書引数のいずれか。
"""


class Code:
    __slots__ = ()


class Lit(Code):
    __slots__ = ("value", "thunk")

    def __init__(self, value):
        self.value = value
        self.thunk = None


class Ref(Code):
    __slots__ = ("hops", "i")

    def __init__(self, hops, i):
        self.hops = hops
        self.i = i


class Global(Code):
    __slots__ = ("slot",)

    def __init__(self, slot):
        self.slot = slot


class Lam(Code):
    __slots__ = ("n", "body")

    def __init__(self, n, body):
        self.n = n
        self.body = body


class Enter(Code):
    """辞書引数のないトップレベル定義: 空のフレームを積んで本体を評価する。"""
    __slots__ = ("body",)

    def __init__(self, body):
        self.body = body


class Bind(Code):
    __slots__ = ("rhs", "body")

    def __init__(self, rhs, body):
        self.rhs = rhs
        self.body = body


class App(Code):
    __slots__ = ("fn", "args")

    def __init__(self, fn, args):
        self.fn = fn
        self.args = args


class Placeholder(Code):
    """型による実装の選択の結果が入る穴。解決後に code が埋まる。"""
    __slots__ = ("code", "group", "type", "hops", "depth", "pos", "is_self")

    def __init__(self, group, type, hops, pos, depth=0):
        self.code = None
        self.group = group
        self.type = type
        self.hops = hops
        self.pos = pos
        self.depth = depth
        self.is_self = False
