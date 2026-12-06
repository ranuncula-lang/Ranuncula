#!/usr/bin/env python3
"""src/msg/messages.tsv から docs/errors.md を作る (0.27、D65。0.27.1 で文面は英語だけ)。
あわせて次のことを確かめる:
- 番号の形 ([EWR] と 4 桁) と重複
- ソースの Msg.p "番号" "文面" が表の文面と一致すること、表の番号 (廃止を除く) がすべて使われていること
- ソースの文字列リテラル (コメントの外) に ASCII 以外の文字がないこと (Rana が出す文字列は英語だけ)
リポジトリの根で python3 tools/gen_messages.py として動かす"""
import re, glob, sys

rows = []
for line in open('src/msg/messages.tsv', encoding='utf-8'):
    if line.startswith('#') or not line.strip():
        continue
    code, en, cat = line.rstrip('\n').split('\t')
    rows.append((code, en, cat))

def retired(cat):
    return cat.startswith('廃止')

errors = []
table = {}
for code, en, cat in rows:
    if code in table: errors.append(f'{code}: 番号が重複しています')
    if not re.fullmatch(r'[EWR]\d{4}', code): errors.append(f'{code}: 番号の形が正しくありません')
    table[code] = (en, cat)

srcs = glob.glob('src/*.ml') + glob.glob('src/*/*.ml') + glob.glob('src/platform/*/*.ml') + glob.glob('bin/*.ml') + glob.glob('browser/*.ml')

def literals(s):
    """コメントの外の文字列リテラル (位置と中身)"""
    i, depth, n = 0, 0, len(s)
    while i < n:
        if s.startswith('(*', i): depth += 1; i += 2; continue
        if depth and s.startswith('*)', i): depth -= 1; i += 2; continue
        if s.startswith("'\"'", i): i += 3; continue
        if depth == 0 and s[i] == '"':
            j = i + 1
            while s[j] != '"':
                j += 2 if s[j] == '\\' else 1
            yield i, s[i + 1:j]
            i = j + 1; continue
        i += 1

used = set()
for f in srcs:
    s = open(f, encoding='utf-8').read()
    for m in re.finditer(r'Msg\.p\s+"([EWR]\d{4})"\s+"((?:[^"\\]|\\.)*)"', s, re.S):
        code, en = m.group(1), m.group(2)
        used.add(code)
        if code not in table:
            errors.append(f'{f}: {code} は表にありません')
        elif retired(table[code][1]):
            errors.append(f'{f}: {code} は廃止した番号です')
        elif table[code][0] != en:
            errors.append(f'{f}: {code} の文面が表と違います: {en}')
    for i, lit in literals(s):
        if re.search(r'[^\x00-\x7f]', lit):
            errors.append(f'{f}:{s.count(chr(10), 0, i) + 1}: 文字列に ASCII 以外の文字があります: {lit[:40]}')
for c, (en, cat) in sorted(table.items()):
    if c not in used and not retired(cat):
        errors.append(f'{c}: ソースで使われていません')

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
    o.write('- 番号は一度付けたら意味を変えません。使わなくなった番号は「廃止」として残し、別の意味に使い回しません。\n')
    o.write('- 文面は英語だけです (0.27.1)。出力の形は `ファイル:行:列: 種類 [番号]: 文面` で、種類は `syntax error`、`type error`、`runtime error`、`warning` のどれかです。\n')
    o.write('- `%s` や `%d` の部分には、名前、型、数などが入ります。\n\n')
    for k in 'EWR':
        o.write(f'## {k}: {kinds[k]}\n\n| 番号 | 文面 | 分類 |\n|---|---|---|\n')
        for code, en, cat in rows:
            if code.startswith(k):
                o.write(f'| {code} | {md(en)} | {md(cat)} |\n')
        o.write('\n')

if errors:
    print('\n'.join(errors), file=sys.stderr)
    sys.exit(1)
print(f'{len(rows)} 個の番号 (廃止 {sum(1 for r in rows if retired(r[2]))} 個)')
