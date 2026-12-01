"""型検査と中間表現への変換。

- Hindley-Milner 型推論 (レベルによる一般化)
- 直和型は名前付きの型として扱い、関数型との単一化で1段展開する (types.py)
- 型による実装の選択: 注釈 + 具体化した定義の並びを「グループ」として持ち、
  名前の各出現を Placeholder として記録し、定義の終わりに解決する。
  解決できず型変数が残るものは、トップレベル定義の辞書引数に回す (辞書渡し)。
"""
from . import core as C
from . import parser as A
from .errors import Source, TypeErr
from .lexer import tokenize
from .prims import PRIMS, prim_value
from .types import (GENERIC, AliasDecl, Scheme, TCon, TFun, TParam, TRigid, TVar,
                    TypeDecl, Unifier, UnifyError, alpha_eq, copy_type, free_vars,
                    fun_chain, generalize, instantiate, lower_levels, prune, rigids,
                    same_type, show_type, unfold)

INT = TypeDecl("Int", 0, "prim")
FLOAT = TypeDecl("Float", 0, "prim")
TEXT = TypeDecl("Text", 0, "prim")
TYPE = TypeDecl("Type", 0, "prim")
ARRAY = TypeDecl("Array", 1, "prim")
MAX_DEPTH = 64


def is_type_name(name):
    return name == "->" or name[0].isupper()


def is_annotation(b):
    if is_type_name(b.name):
        return False
    h = A.first_name(b.rhs)
    return h is not None and is_type_name(h)


def pct_index(name):
    if len(name) > 1 and name[0] == "%" and name[1:].isdigit():
        return int(name[1:])
    return None


# ---- 名前の環境の要素 -------------------------------------------------------
class LamFrame:
    kind = "lam"

    def __init__(self, types):
        self.types = types


class BindFrame:
    kind = "bind"

    def __init__(self, name, mono):
        self.name = name
        self.mono = mono
        self.scheme = None


class DictFrame:
    kind = "dicts"


class GlobalDef:
    def __init__(self, name, slot, scheme, is_lambda):
        self.name = name
        self.slot = slot
        self.scheme = scheme
        self.is_lambda = is_lambda


class SelfMono:
    """定義中の自分自身 (単相の再帰)。"""

    def __init__(self, name, type):
        self.name = name
        self.type = type
        self.refs = []


class Group:
    """型による実装の選択を行う名前。scheme は注釈。"""

    def __init__(self, name, scheme):
        self.name = name
        self.scheme = scheme
        self.instances = []


class Tentative:
    """注釈付きの定義の右辺を検査している間の名前。実装か多相関数かは検査後に決まる。"""

    def __init__(self, group):
        self.group = group
        self.occ = []


class Instance:
    def __init__(self, group, slot, scheme, skolems, gens, pending, body, pos):
        self.group = group
        self.slot = slot
        self.scheme = scheme       # 制約は solve 後に入る
        self.skolems = skolems
        self.gens = gens
        self.pending = pending
        self.body = body
        self.pos = pos
        self.state = "pending"     # pending | solving | done
        self.self_refs = []


class VarMap:
    def __init__(self, level):
        self.level = level
        self.vars = {}
        self.order = []

    def get(self, name):
        if name == "_":
            v = TVar(self.level)
            self.order.append(v)
            return v
        if name not in self.vars:
            v = TVar(self.level, name)
            self.vars[name] = v
            self.order.append(v)
        return self.vars[name]


class Checker:
    def __init__(self):
        self.U = Unifier()
        self.level = 0
        self.scope = []
        self.pending = None
        self.globals = {}
        self.tenv = {"Int": INT, "Float": FLOAT, "Text": TEXT, "Type": TYPE, "Array": ARRAY}
        self.codes = []          # スロット -> 中間表現
        self.slot_names = []
        self.printable = []      # 表示用: 辞書引数のないトップレベル定義
        self.user_report = []    # check コマンド用 (名前, 説明)
        self.in_prelude = True

    # ------------------------------------------------------------------ 共通
    def set_level(self, lv):
        self.level = lv
        self.U.level = lv

    def unify(self, a, b, pos, what):
        try:
            self.U.unify(a, b)
        except UnifyError:
            names = {}
            raise TypeErr(f"{what}: `{show_type(a, names)}` と `{show_type(b, names)}` が一致しません", pos)

    def new_slot(self, name):
        self.codes.append(None)
        self.slot_names.append(name)
        return len(self.codes) - 1

    def new_ph(self, group, t, pos):
        ph = C.Placeholder(group, t, len(self.scope) - 1, pos)
        self.pending.append(ph)
        return ph

    def begin_def(self):
        self.scope = [DictFrame()]
        self.set_level(1)
        self.pending = []
        return self.pending

    def end_def(self):
        self.U.trail.clear()
        self.scope = []
        self.set_level(0)
        self.pending = None

    # ------------------------------------------------------------ 型の式
    def conv_type(self, e, vm, nparams=None):
        """型の式の AST を型に変換する。vm が None なら小文字の型変数は使えない。"""
        if isinstance(e, A.Var):
            name = e.name
            k = pct_index(name)
            if k is not None:
                if nparams is None:
                    raise TypeErr("型の中の `%n` は型の定義の中でのみ使えます (依存型は v0.1 プロトでは未対応)", e.pos)
                if not 1 <= k <= nparams:
                    raise TypeErr(f"`{name}` に対応する引数がありません", e.pos)
                return TParam(k - 1)
            if name in ("Sum", "Fields"):
                raise TypeErr(f"`{name}` は型の定義の右辺でのみ使えます", e.pos)
            if name == "->":
                raise TypeErr("`->` には引数の型と返り値の型が必要です", e.pos)
            if is_type_name(name):
                return self.type_app(name, [], e.pos)
            if vm is None:
                raise TypeErr(f"ここでは型変数 `{name}` は使えません", e.pos)
            return vm.get(name)
        if isinstance(e, A.App) and isinstance(e.fn, A.Var):
            name = e.fn.name
            if name == "->":
                if len(e.args) < 2:
                    raise TypeErr("`->` には引数の型と返り値の型が必要です", e.pos)
                ts = [self.conv_type(a, vm, nparams) for a in e.args]
                return fun_chain(ts[:-1], ts[-1])
            if name in ("Sum", "Fields"):
                raise TypeErr(f"`{name}` は型の定義の右辺でのみ使えます", e.pos)
            if is_type_name(name):
                return self.type_app(name, [self.conv_type(a, vm, nparams) for a in e.args], e.pos)
        raise TypeErr("型の式として正しくありません", e.pos)

    def type_app(self, name, args, pos):
        d = self.tenv.get(name)
        if d is None:
            raise TypeErr(f"型 `{name}` は定義されていません", pos)
        if d.arity != len(args):
            raise TypeErr(f"型 `{name}` には引数が {d.arity} 個必要です ({len(args)} 個あります)", pos)
        if isinstance(d, AliasDecl):
            from .types import subst_params
            return subst_params(d.template, args)
        return TCon(d, args)

    def annotation_scheme(self, e):
        vm = VarMap(GENERIC)
        return Scheme(self.conv_type(e, vm)), vm.order

    def define_type(self, b):
        rhs = b.rhs
        n = 0
        body = rhs
        if isinstance(rhs, A.Lam):
            for p in rhs.types:
                if not (isinstance(p, A.Var) and p.name == "Type"):
                    raise TypeErr("型の定義の引数は `Type` のみ対応しています", p.pos)
            n = len(rhs.types)
            body = rhs.body
        head = body.fn if isinstance(body, A.App) else body
        if isinstance(head, A.Var) and head.name == "Sum":
            decl = TypeDecl(b.name, n, "sum")
            self.tenv[b.name] = decl     # 再帰的な参照のため先に登録する
            ctors = body.args if isinstance(body, A.App) else []
            for c in ctors:
                if isinstance(c, A.Var) and c.name == "Fields":
                    decl.ctors.append([])
                elif isinstance(c, A.App) and isinstance(c.fn, A.Var) and c.fn.name == "Fields":
                    decl.ctors.append([self.conv_type(f, None, n) for f in c.args])
                else:
                    raise TypeErr("`Sum` の引数は `(Fields ...)` で書いてください", c.pos)
        else:
            self.tenv[b.name] = AliasDecl(b.name, n, self.conv_type(body, None, n))
        if not self.in_prelude:
            self.user_report.append((b.name, "型"))

    def prim_type(self, name):
        src = Source(f"<組み込み {name}>", PRIMS[name][0])
        ast = A.Parser(tokenize(src)).parse_program()
        vm = VarMap(GENERIC)
        t, _, _ = instantiate(Scheme(self.conv_type(ast, vm)), self.level)
        return t

    # ------------------------------------------------------------ 推論
    def infer(self, e):
        if isinstance(e, A.Var):
            return self.infer_var(e)
        if isinstance(e, A.Num):
            if e.is_float:
                return TCon(FLOAT, []), C.Lit(e.value)
            if not -(1 << 63) <= e.value < (1 << 63):
                raise TypeErr("整数リテラルが 64bit の範囲を超えています", e.pos)
            return TCon(INT, []), C.Lit(e.value)
        if isinstance(e, A.Str):
            return TCon(TEXT, []), C.Lit(e.value)
        if isinstance(e, A.App):
            tf, cf = self.infer(e.fn)
            codes = []
            for a in e.args:
                ta, ca = self.infer(a)
                p, r = self.expect_fun(tf, a.pos)
                self.unify(p, ta, a.pos, "引数の型が合いません")
                tf = r
                codes.append(ca)
            return tf, C.App(cf, codes)
        if isinstance(e, A.Lam):
            vm = VarMap(self.level)
            ps = [self.conv_type(t, vm) for t in e.types]
            self.scope.append(LamFrame(ps))
            tb, cb = self.infer(e.body)
            self.scope.pop()
            return fun_chain(ps, tb), C.Lam(len(ps), cb)
        if isinstance(e, A.Bind):
            return self.infer_bind(e)
        raise TypeErr("内部エラー: 不明な式", getattr(e, "pos", None))

    def expect_fun(self, t, pos):
        t = prune(t)
        if type(t) is TCon and t.decl.kind == "sum":
            t = unfold(t, self.level)
        if type(t) is TFun:
            return t.a, t.b
        if type(t) is TVar:
            a, b = TVar(self.level), TVar(self.level)
            self.unify(t, TFun(a, b), pos, "関数ではありません")
            return a, b
        raise TypeErr(f"関数ではない値 (型 `{show_type(t)}`) に引数を適用しています", pos)

    def infer_var(self, e):
        name = e.name
        k = pct_index(name)
        if k is not None:
            for idx in range(len(self.scope) - 1, -1, -1):
                fr = self.scope[idx]
                if fr.kind == "lam":
                    if not 1 <= k <= len(fr.types):
                        raise TypeErr(f"`{name}` に対応する引数がありません (引数は {len(fr.types)} 個)", e.pos)
                    return fr.types[k - 1], C.Ref(len(self.scope) - 1 - idx, k - 1)
            raise TypeErr(f"`{name}` はラムダの外では使えません", e.pos)
        if is_type_name(name):
            raise TypeErr(f"型の名前 `{name}` を値として使うことは v0.1 プロトでは未対応です", e.pos)
        for idx in range(len(self.scope) - 1, -1, -1):
            fr = self.scope[idx]
            if fr.kind == "bind" and fr.name == name:
                hops = len(self.scope) - 1 - idx
                if fr.scheme is not None:
                    t, _, _ = instantiate(fr.scheme, self.level)
                else:
                    t = fr.mono
                return t, C.Ref(hops, 0)
        ent = self.globals.get(name)
        if isinstance(ent, GlobalDef):
            t, cons, _ = instantiate(ent.scheme, self.level)
            if not cons:
                return t, C.Global(ent.slot)
            phs = [self.new_ph(g, ct, e.pos) for g, ct in cons]
            return t, C.App(C.Global(ent.slot), phs)
        if isinstance(ent, SelfMono):
            ph = C.Placeholder(None, ent.type, len(self.scope) - 1, e.pos)
            ent.refs.append(ph)
            return ent.type, ph
        if isinstance(ent, Group):
            t, _, _ = instantiate(ent.scheme, self.level)
            return t, self.new_ph(ent, t, e.pos)
        if isinstance(ent, Tentative):
            t, _, _ = instantiate(ent.group.scheme, self.level)
            ph = self.new_ph(ent.group, t, e.pos)
            ent.occ.append(ph)
            return t, ph
        if name in PRIMS:
            return self.prim_type(name), C.Lit(prim_value(name))
        raise TypeErr(f"名前 `{name}` は定義されていません", e.pos)

    # ------------------------------------------------- 式の中の束縛 (ローカル)
    def infer_bind(self, e):
        if is_type_name(e.name):
            old = self.tenv
            self.tenv = dict(old)
            self.define_type(e)
            r = self.infer(e.body)
            self.tenv = old
            return r
        if is_annotation(e):
            sch, _ = self.annotation_scheme(e.rhs)
            nxt = e.body
            if not (isinstance(nxt, A.Bind) and nxt.name == e.name and not is_annotation(nxt)):
                raise TypeErr(f"型注釈 `{e.name}` の直後に同じ名前の定義がありません", e.pos)
            return self.local_def(nxt, sch)
        return self.local_def(e, None)

    def local_def(self, e, ann):
        name = e.name
        outer = self.level
        self.set_level(outer + 1)
        inst_vars = []
        if ann is not None:
            mono, _, mapping = instantiate(ann, self.level)
            inst_vars = list(mapping.values())
        else:
            mono = TVar(self.level)
        fr = BindFrame(name, mono)
        before = len(self.pending)
        self.scope.append(fr)
        t, crhs = self.infer(e.rhs)
        self.set_level(outer)
        if ann is not None:
            self.unify(mono, t, e.rhs.pos, f"`{name}` の定義の型が注釈と一致しません")
            if not self.is_general(inst_vars):
                raise TypeErr(f"`{name}`: 式の中の束縛では、型による実装の選択は v0.1 プロトでは未対応です", e.pos)
            for v in inst_vars:
                prune(v).ref = TRigid(v.hint or "a")
            fr.scheme = ann
        else:
            self.unify(mono, t, e.rhs.pos, f"`{name}` の再帰的な使い方の型が一致しません")
            for ph in self.pending[before:]:
                lower_levels(ph.type, outer)
            generalize(t, outer)
            fr.scheme = Scheme(t)
        fr.mono = None
        b = e.body
        if (ann is not None and isinstance(b, A.Bind) and b.name == name
                and not is_annotation(b)):
            tb, cb = self.local_def(b, ann)
        else:
            tb, cb = self.infer(b)
        self.scope.pop()
        return tb, C.Bind(crhs, cb)

    @staticmethod
    def is_general(inst_vars):
        rs = [prune(v) for v in inst_vars]
        return all(type(r) is TVar for r in rs) and len({id(r) for r in rs}) == len(rs)

    # --------------------------------------------- 実装の選択 (制約の解決)
    def candidates(self, group, t):
        res = []
        for inst in group.instances:
            m = self.U.mark()
            try:
                it, _, _ = instantiate(Scheme(inst.scheme.type), self.level)
                self.U.unify(it, t)
                res.append(inst)
            except UnifyError:
                pass
            self.U.rollback(m)
        return res

    def commit(self, ph, inst, owner):
        if inst.state == "pending":
            self.finalize_instance(inst)
        if inst.state == "solving":
            if inst is not owner:
                raise TypeErr(f"`{ph.group.name}` の実装どうしの相互再帰は v0.1 プロトでは未対応です", ph.pos)
            it, _, mapping = instantiate(Scheme(inst.scheme.type), self.level)
            self.U.unify(it, ph.type)
            for g, sk in zip(inst.gens, inst.skolems):
                if prune(mapping.get(g, sk)) is not sk:
                    raise TypeErr(f"`{ph.group.name}` の実装の中で、別の型での再帰呼び出しは v0.1 プロトでは未対応です", ph.pos)
            inst.self_refs.append(ph)
            return []
        it, cons, _ = instantiate(inst.scheme, self.level)
        self.U.unify(it, ph.type)
        subs = [C.Placeholder(g, ct, ph.hops, ph.pos, ph.depth + 1) for g, ct in cons]
        for s in subs:
            if s.depth > MAX_DEPTH:
                raise TypeErr(f"`{s.group.name}` の実装の解決が終わりません "
                              "(実装が必要とする型が元の型より小さくなっていません)", ph.pos)
        ph.code = C.App(C.Global(inst.slot), subs) if subs else C.Global(inst.slot)
        return subs

    def solve(self, pending, deferable, owner=None):
        """制約を解決する。辞書引数に回した制約の並び [(Group, Type)] を返す。"""
        work = [ph for ph in pending if not ph.is_self and ph.code is None]
        changed = True
        while changed:
            changed = False
            for ph in list(work):
                cands = self.candidates(ph.group, ph.type)
                if len(cands) == 1:
                    work.remove(ph)
                    work.extend(self.commit(ph, cands[0], owner))
                    changed = True
        deferred = []
        for ph in work:
            if deferable(ph.type):
                for i, (g, t) in enumerate(deferred):
                    if g is ph.group and same_type(t, ph.type):
                        break
                else:
                    deferred.append((ph.group, ph.type))
                    i = len(deferred) - 1
                ph.code = C.Ref(ph.hops, i)
                continue
            cands = self.candidates(ph.group, ph.type)
            ty = show_type(ph.type)
            if not cands:
                raise TypeErr(f"`{ph.group.name}` の型 `{ty}` に対する実装がありません", ph.pos)
            raise TypeErr(f"`{ph.group.name}` の型 `{ty}` に合う実装が {len(cands)} 個あり、1つに選べません", ph.pos)
        return deferred

    @staticmethod
    def self_code(slot, k, hops):
        if k == 0:
            return C.Global(slot)
        return C.App(C.Global(slot), [C.Ref(hops, i) for i in range(k)])

    @staticmethod
    def wrap_body(k, body):
        return C.Lam(k, body) if k else C.Enter(body)

    def finalize_instance(self, inst):
        if inst.state != "pending":
            return
        inst.state = "solving"
        skset = set(inst.skolems)
        deferred = self.solve(inst.pending, self.rigid_deferable(skset), owner=inst)
        back = dict(zip(inst.skolems, inst.gens))
        inst.scheme.constraints = [(g, copy_type(t, lambda x: back.get(x) if type(x) is TRigid else None))
                                   for g, t in deferred]
        k = len(deferred)
        self.codes[inst.slot] = self.wrap_body(k, inst.body)
        for ph in inst.self_refs:
            ph.code = self.self_code(inst.slot, k, ph.hops)
        inst.state = "done"

    @staticmethod
    def rigid_deferable(skset):
        def f(t):
            return bool(skset & set(rigids(t))) and not free_vars(t)
        return f

    # ------------------------------------------------ トップレベルの定義
    def check_program(self, prelude_ast, user_ast):
        items = []
        e = prelude_ast
        while isinstance(e, A.Bind):
            items.append((e, True))
            e = e.body
        e = user_ast
        while isinstance(e, A.Bind):
            items.append((e, False))
            e = e.body
        final = e

        i = 0
        while i < len(items):
            b, pre = items[i]
            self.in_prelude = pre
            if is_type_name(b.name):
                self.define_type(b)
                i += 1
            elif is_annotation(b):
                sch, vars_ = self.annotation_scheme(b.rhs)
                j = i + 1
                run = []
                while j < len(items) and items[j][0].name == b.name and not is_annotation(items[j][0]):
                    run.append(items[j][0])
                    j += 1
                if not run:
                    raise TypeErr(f"型注釈 `{b.name}` の直後に同じ名前の定義がありません", b.pos)
                self.process_run(b.name, sch, run)
                i = j
            else:
                self.process_plain(b)
                i += 1
        self.in_prelude = False

        self.begin_def()
        t, code = self.infer(final)
        self.solve(self.pending, lambda t: False)
        self.end_def()
        return t, C.Enter(code)

    def process_plain(self, b):
        slot = self.new_slot(b.name)
        self.begin_def()
        ent = SelfMono(b.name, TVar(1))
        self.globals[b.name] = ent
        t, code = self.infer(b.rhs)
        self.unify(ent.type, t, b.rhs.pos,
                   f"`{b.name}` の再帰的な使い方の型が一致しません "
                   "(直和型の値を受け取る再帰関数には型注釈が必要です)")
        deferred = self.solve(self.pending, lambda t: any(v.level > 0 for v in free_vars(t)))
        generalize(t, 0)
        for g, ct in deferred:
            if any(v.level != GENERIC for v in free_vars(ct)):
                raise TypeErr(f"`{g.name}` の型 `{show_type(ct)}` が決まらず、実装を選べません", b.pos)
        k = len(deferred)
        for ph in ent.refs:
            ph.code = self.self_code(slot, k, ph.hops)
        self.end_def()
        self.codes[slot] = self.wrap_body(k, code)
        gd = GlobalDef(b.name, slot, Scheme(t, deferred), isinstance(b.rhs, A.Lam))
        self.globals[b.name] = gd
        self.register(gd)

    def register(self, gd):
        if not gd.scheme.constraints:
            self.printable.append(gd)
        if not self.in_prelude:
            self.user_report.append((gd.name, self.scheme_text(gd.scheme)))

    @staticmethod
    def scheme_text(s):
        names = {}
        txt = show_type(s.type, names)
        if s.constraints:
            txt += "   ;; 必要な実装: " + ", ".join(
                f"{g.name} : {show_type(t, names)}" for g, t in s.constraints)
        return txt

    def process_run(self, name, ann, run):
        prev = self.globals.get(name)
        if isinstance(prev, Group) and alpha_eq(prev.scheme.type, ann.type):
            group = prev                       # 同じ注釈: 既存の実装に追加・置き換え
        else:
            group = Group(name, ann)
        new_insts = []
        for d in run:
            slot = self.new_slot(name)
            pending = self.begin_def()
            tent = Tentative(group)
            self.globals[name] = tent
            inst_t, _, mapping = instantiate(ann, self.level)
            inst_vars = list(mapping.values())
            t, code = self.infer(d.rhs)
            self.unify(inst_t, t, d.rhs.pos, f"`{name}` の定義の型が注釈と一致しません")
            if self.is_general(inst_vars):
                # 普通の (多相) 関数。自分への参照は単相の再帰。
                for ph in tent.occ:
                    pending.remove(ph)
                    ph.is_self = True
                    self.unify(ph.type, inst_t, ph.pos, f"`{name}` の再帰的な使い方の型が一致しません")
                sks = []
                for v in inst_vars:
                    r = TRigid(v.hint or "a")
                    prune(v).ref = r
                    sks.append(r)
                deferred = self.solve(pending, self.rigid_deferable(set(sks)))
                gens = list(mapping.keys())
                back = dict(zip(sks, gens))
                cons = [(g, copy_type(ct, lambda x: back.get(x) if type(x) is TRigid else None))
                        for g, ct in deferred]
                k = len(deferred)
                for ph in tent.occ:
                    ph.code = self.self_code(slot, k, ph.hops)
                self.end_def()
                self.codes[slot] = self.wrap_body(k, code)
                gd = GlobalDef(name, slot, Scheme(ann.type, cons), isinstance(d.rhs, A.Lam))
                self.globals[name] = gd
                self.register(gd)
                continue
            # 型を具体化した定義: 実装として登録する
            sks, gens = [], []
            for v in free_vars(inst_t):
                if v.level > 0:
                    r = TRigid(v.hint or "a")
                    v.ref = r
                    sks.append(r)
                    gens.append(TVar(GENERIC, r.name))
            back = dict(zip(sks, gens))
            itype = copy_type(inst_t, lambda x: back.get(x) if type(x) is TRigid else None)
            self.end_def()
            inst = Instance(group, slot, Scheme(itype), sks, gens, pending, code, d.pos)
            for o in new_insts:
                if alpha_eq(o.scheme.type, itype):
                    raise TypeErr(f"`{name}` の型 `{show_type(itype)}` の実装が重複しています", d.pos)
            group.instances = [o for o in group.instances if not alpha_eq(o.scheme.type, itype)]
            group.instances.append(inst)
            new_insts.append(inst)
            self.globals[name] = group
        self.set_level(1)
        for inst in new_insts:
            self.finalize_instance(inst)
        self.set_level(0)
        if not self.in_prelude:
            for inst in new_insts:
                self.user_report.append((name, self.scheme_text(inst.scheme) + "   ;; 実装"))
