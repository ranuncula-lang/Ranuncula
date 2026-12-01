"""コマンドライン: python3 -m ranuncula (run|check) FILE  /  python3 -m ranuncula -e 'EXPR'"""
import argparse
import sys
import threading
from pathlib import Path

from .checker import Checker
from .errors import RnclError, RuntimeErr, Source
from .parser import parse
from .printer import Printer
from .runtime import Thunk, load_globals
from .types import show_type

PRELUDE = Path(__file__).with_name("prelude.rncl")


def run_source(name, text, mode="run", out=sys.stdout):
    ck = Checker()
    prelude = parse(Source(str(PRELUDE.name), PRELUDE.read_text(encoding="utf-8")))
    user = parse(Source(name, text))
    t, code = ck.check_program(prelude, user)
    if mode == "check":
        for n, desc in ck.user_report:
            print(f"{n} : {desc}", file=out)
        print(f";; 最後の式の型: {show_type(t)}", file=out)
        return
    load_globals(ck.codes)
    try:
        print(Printer(ck).show(Thunk(code, None), t), file=out)
    except RecursionError:
        raise RuntimeErr("再帰が深すぎます (Python のスタックの上限に達しました)")


def main(argv=None):
    ap = argparse.ArgumentParser(prog="ranuncula", description="Ranuncula v0.1.0 プロトタイプ処理系")
    ap.add_argument("mode", nargs="?", choices=["run", "check"], default="run",
                    help="run: 実行して最後の式の値を表示 / check: 型だけ表示")
    ap.add_argument("file", nargs="?", help=".rncl ファイル")
    ap.add_argument("-e", dest="expr", help="ファイルの代わりに式を直接与える")
    a = ap.parse_args(argv)
    if a.expr is not None:
        name, text = "<-e>", a.expr
    elif a.file:
        name, text = a.file, Path(a.file).read_text(encoding="utf-8")
    else:
        ap.error("ファイルか -e が必要です")

    result = {"code": 0}

    def work():
        try:
            run_source(name, text, a.mode)
        except RnclError as e:
            print(e.render(), file=sys.stderr)
            result["code"] = 1

    # 遅延評価は Python の再帰を深く使うため、大きなスタックのスレッドで動かす
    sys.setrecursionlimit(1_000_000)
    threading.stack_size(512 * 1024 * 1024)
    th = threading.Thread(target=work)
    th.start()
    th.join()
    return result["code"]


if __name__ == "__main__":
    sys.exit(main())
