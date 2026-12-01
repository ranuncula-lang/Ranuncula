"""tests/cases/*.rncl を実行し、先頭の `;; expect:` / `;; error:` と照合する。"""
import io
import sys
import threading
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
sys.path.insert(0, str(ROOT))

from ranuncula.__main__ import run_source  # noqa: E402
from ranuncula.errors import RnclError  # noqa: E402


def run_case(path):
    text = path.read_text(encoding="utf-8")
    first = text.splitlines()[0]
    out = io.StringIO()
    try:
        run_source(path.name, text, "run", out)
        got, err = out.getvalue().strip(), None
    except RnclError as e:
        got, err = None, e.render()
    if first.startswith(";; expect: "):
        want = first[len(";; expect: "):]
        return got == want, f"want {want!r}, got {got!r} {err or ''}"
    if first.startswith(";; error: "):
        want = first[len(";; error: "):]
        return err is not None and want in err, f"want error containing {want!r}, got {got!r} {err or ''}"
    return False, "先頭行に ;; expect: か ;; error: がありません"


def main():
    failed = 0
    cases = sorted((ROOT / "tests" / "cases").glob("*.rncl"))
    for p in cases:
        ok, msg = run_case(p)
        print(("ok   " if ok else "FAIL ") + p.name + ("" if ok else "\n     " + msg))
        failed += not ok
    print(f"{len(cases) - failed}/{len(cases)} passed")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.setrecursionlimit(1_000_000)
    threading.stack_size(512 * 1024 * 1024)
    res = {}
    t = threading.Thread(target=lambda: res.setdefault("rc", main()))
    t.start()
    t.join()
    sys.exit(res["rc"])
