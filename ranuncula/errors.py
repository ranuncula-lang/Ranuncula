"""エラーとソース位置。"""
import bisect


class Source:
    def __init__(self, name, text):
        self.name = name
        self.text = text
        self.line_starts = [0] + [i + 1 for i, c in enumerate(text) if c == "\n"]

    def linecol(self, off):
        ln = bisect.bisect_right(self.line_starts, off) - 1
        return ln + 1, off - self.line_starts[ln] + 1

    def line_text(self, ln):
        start = self.line_starts[ln - 1]
        end = self.text.find("\n", start)
        return self.text[start:end if end >= 0 else len(self.text)]


class Pos:
    __slots__ = ("src", "off")

    def __init__(self, src, off):
        self.src = src
        self.off = off

    def __repr__(self):
        ln, col = self.src.linecol(self.off)
        return f"{self.src.name}:{ln}:{col}"


class RnclError(Exception):
    kind = "エラー"

    def __init__(self, msg, pos=None):
        super().__init__(msg)
        self.msg = msg
        self.pos = pos

    def render(self):
        if self.pos is None:
            return f"{self.kind}: {self.msg}"
        ln, col = self.pos.src.linecol(self.pos.off)
        line = self.pos.src.line_text(ln)
        return (f"{self.pos.src.name}:{ln}:{col}: {self.kind}: {self.msg}\n"
                f"  {line}\n  {' ' * (col - 1)}^")


class SyntaxErr(RnclError):
    kind = "構文エラー"


class TypeErr(RnclError):
    kind = "型エラー"


class RuntimeErr(RnclError):
    kind = "実行時エラー"
