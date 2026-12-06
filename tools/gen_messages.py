#!/usr/bin/env python3
"""src/msg/messages.tsv から src/msg/msg_table.ml と docs/errors.md を作る (0.27、D65)。
あわせて、ソースの Msg.p "番号" "日本語" が表の日本語と一致するか、日本語と英語の書式の変換の並びが同じかを確かめる。
リポジトリの根で python3 tools/gen_messages.py として動かす"""
import re, glob, sys

rows = []
for line in open('src/msg/messages.tsv', encoding='utf-8'):
    if line.startswith('#') or not line.strip():
        continue
    code, ja, en, desc = line.rstrip('\n').split('\t')
    rows.append((code, ja, en, desc))

conv = re.compile(r'%%|%[-0-9.]*[sdixXfS]')
def convs(f):
    return [c for c in conv.findall(f) if c != '%%']

errors = []
codes = set()
for code, ja, en, _ in rows:
    if code != '-':
        if code in codes: errors.append(f'{code}: 番号が重複しています')
        codes.add(code)
        if not re.fullmatch(r'[EWR]\d{4}', code): errors.append(f'{code}: 番号の形が正しくありません')
    if convs(ja) != convs(en):
        errors.append(f'{code} {ja}: 日本語と英語の変換の並びが違います ({convs(ja)} / {convs(en)})')

# ソースの Msg.p "番号" "日本語" を確かめる
table = {c: ja for c, ja, _, _ in rows if c != '-'}
used = set()
srcs = glob.glob('src/*.ml') + glob.glob('src/platform/*/*.ml') + glob.glob('bin/*.ml') + glob.glob('browser/*.ml')
for f in srcs:
    s = open(f, encoding='utf-8').read()
    for m in re.finditer(r'Msg\.p\s+"([EWR]\d{4})"\s+"((?:[^"\\]|\\.)*)"', s):
        code, ja = m.group(1), m.group(2)
        used.add(code)
        if code not in table:
            errors.append(f'{f}: {code} は表にありません')
        elif table[code] != ja:
            errors.append(f'{f}: {code} の日本語が表と違います: {ja}')
for c in sorted(codes - used):
    errors.append(f'{c}: ソースで使われていません')
def lit(s):
    return '"' + s + '"'

with open('src/msg/msg_table.ml', 'w', encoding='utf-8') as o:
    o.write('(* tools/gen_messages.py が src/msg/messages.tsv から作る。直接は編集しない *)\n\n')
    o.write('(* 番号と英語の書式 *)\nlet coded = [|\n')
    for code, ja, en, _ in rows:
        if code != '-':
            o.write(f'  ({lit(code)}, {lit(en)});\n')
    o.write('|]\n\n(* 部分の文面: 日本語と英語 *)\nlet parts = [|\n')
    for code, ja, en, _ in rows:
        if code == '-':
            o.write(f'  ({lit(ja)}, {lit(en)});\n')
    o.write('|]\n')

def md(s):
    # OCaml の文字列リテラルの中身を、表に載せる文字列にする
    s = s.replace('\\"', '"').replace('\\\\', '\\').replace('\\n', ' ').replace('%%', '%')
    return s.replace('|', '\\|')

kinds = {'E': '検査のエラー (終了コード 2)', 'W': '警告', 'R': '実行時の失敗 (終了コード 3)'}
with open('docs/errors.md', 'w', encoding='utf-8') as o:
    o.write('# 診断と実行時の失敗の番号\n\n')
    o.write('Rana が出す診断 (検査のエラーと警告) と実行時の失敗の一覧です (仕様 D65。文面は処理系が定める)。'
            'このファイルは `tools/gen_messages.py` が `src/msg/messages.tsv` から作ります。\n\n')
    o.write('- 番号の頭の文字は種類を表します。`E` は検査のエラー (字句、構文、型、名前、読み込み)、`W` は警告、`R` は実行時の失敗です。\n')
    o.write('- 番号は一度付けたら意味を変えません。使わなくなった番号は、別の意味に使い回しません。\n')
    o.write('- 文面は英語が標準です。環境変数 `RANA_LANG=ja` か、コマンドラインの `--lang ja` で日本語にします (`--lang` が優先)。ブラウザ版は `run`、`check`、`test` の引数の `lang` で選びます。\n')
    o.write('- `%s` や `%d` の部分には、名前、型、数などが入ります。\n\n')
    for k in 'EWR':
        o.write(f'## {k}: {kinds[k]}\n\n| 番号 | 英語 | 日本語 | 分類 |\n|---|---|---|---|\n')
        for code, ja, en, desc in rows:
            if code.startswith(k):
                o.write(f'| {code} | {md(en)} | {md(ja)} | {md(desc)} |\n')
        o.write('\n')
    o.write('## 番号のない部分の文面\n\n説明に添える補足や、表示に使う語です。番号は付けず、日本語の文面で引きます。\n\n| 英語 | 日本語 |\n|---|---|\n')
    for code, ja, en, desc in rows:
        if code == '-':
            o.write(f'| {md(en)} | {md(ja)} |\n')
if errors:
    print('\n'.join(errors), file=sys.stderr)
    sys.exit(1)

print(f'{len(codes)} 個の番号、{sum(1 for r in rows if r[0] == "-")} 個の部分の文面')
