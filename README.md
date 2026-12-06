# Rana

言語 Ranuncula の標準実装 Rana です。言語仕様 Draft 0.27 (`docs/spec.typ`) に従います。コマンド名は `rana`、ソースファイルの拡張子は `.rncl` です。

## 使い方

OCaml 4.14 以上、dune 3、多倍長整数のための zarith、wasm の拡張を動かすための Rust (cargo) が必要です。ビルドの中で cargo が `wasmhost/` (wasmtime を包んだライブラリ) を作り、Rana に静的にリンクします。初回のビルドでは crates.io から依存する crate を取得し、時間がかかります (数分)。cargo の出力はリポジトリの `_cargo/` に置きます。
4.14.1 と 5.5.2 で動作を確認しています。

Nix を使う場合は、devshell に OCaml・dune・zarith・cargo・rustc・ocaml-lsp・ocamlformat・utop が入っています。

```bash
nix develop
```

```bash
nix build
```

Nix を使わない場合 (Ubuntu):

```bash
sudo apt-get install ocaml-nox ocaml-dune libzarith-ocaml-dev cargo
```

```bash
dune build
```

プログラムは `#ns(名前 ...)` (名前空間) と `#project(...)` を並べたソースからなり、エントリポイントは `main.main` (`#project` の `entry` で変えられる) です。`main.main` の型が `Io a` なら、その入出力を実行します。

```bash
cd examples/sample && dune exec rana
```

```bash
dune exec rana -- test examples/tests.rncl
```

```bash
dune exec rana -- -e '#ns(main main : #pipe(#list(1 2 3) (\ _ , %1 0 (\ _ _ , %1))))'
```

```bash
dune test
```

| 使い方 | 内容 |
|---|---|
| `rana [run]` | 起動したフォルダをプロジェクトのフォルダとして、仕様「読み込むソース」のとおりに読み込み (`proj.rncl` か `main.rncl` の `#project`、なければ直下の `.rncl`)、`main.main` を評価して表示する。型が `Io` なら実行する |
| `rana [run] FILE [ARG...]` | 指定したファイルだけを読み込む。そのファイルの `#project` は無視して警告する (N56)。プロジェクトのフォルダ (`#extern` のパスの基準) は、そのファイルがあるフォルダ (D49) |
| `rana [run] -e SOURCE [ARG...]` | ソースを直接与える (Rana の拡張)。プロジェクトのフォルダは起動したフォルダ。ファイルを1つ指定した場合と同じく、単独のソースのモード (`#ns` に包まない束縛の並びを書ける。N81) |
| `rana [run] -- ARG...` | ファイルを指定せずに、プログラムへの引数を渡す |
| `rana [run] --max-memory SIZE ...` | 使うメモリの上限 (`512M`、`2G` など。`0` は上限なし)。環境変数 `RANA_MAX_MEMORY` でも指定できる。既定は物理メモリの半分 |
| `rana check ...` | 実行せず、定義の型 (実装・必要な辞書を含む) を完全な名前で表示する |
| `rana test ...` | すべての名前空間の、型が `Test` のトップレベルの定義を評価し、完全な名前で結果を表示する。終了コードは下の表 (D57) |

エラーと警告は標準エラー出力に `ファイル:行:列: 種類 [番号]: 文面` の形で出します (例: `main.rncl:3:8: type error [E0447]: the name \`nothing\` is not defined`)。

**診断の番号 (0.27、D65)**: すべての診断 (検査のエラー、警告) と実行時の失敗に、番号を付けています。`E` は検査のエラー (終了コード 2)、`W` は警告、`R` は実行時の失敗 (終了コード 3) で、後ろの 4 桁は分類ごとの通し番号です (`E01xx` 字句、`E02xx` 構文、`E03xx` 構文糖、`E04xx`〜`E05xx` 型・名前・実装・パターン、`E06xx` 読み込み、`E07xx` 拡張のモジュール、`E08xx` コマンドライン、`E0999` と `R0999` は処理系の誤り)。番号は一度付けたら意味を変えず、使わなくなった番号は廃止として残します (0.27.1 で `--lang` をなくし、`E0805` を廃止)。Rana が出す文字列は英語だけです (0.27.1)。`rana test` の結果の行、`test.eq` の失敗の理由、`io-error` の説明、`show` を持たない値の表示 (`<function>`) も英語です。一覧 (番号、文面、分類) は [docs/errors.md](docs/errors.md) です。番号と文面の表は `src/msg/messages.tsv` で、`python3 tools/gen_messages.py` が `docs/errors.md` を作ります。このとき、ソースの `Msg.p "番号" "文面"` と表の一致と、ソースの文字列リテラルに ASCII 以外の文字がないことも確かめます。

**引数の渡し方 (D49)**: rana 自身への指定 (`run` などのコマンドと `--max-memory`) は、ファイル (または `-e SOURCE`、`--`) より前に書きます。ファイルより後ろは、`-` で始まるものも `--` も含めて、すべてそのままプログラムへの引数になり、プログラムは渡された順に `io.args` で受け取ります。rana 自身への指定とファイルの名前は `io.args` に含まれません。

```bash
rana run --max-memory 1G tool.rncl input.txt --verbose
```

この例では、`io.args` は `#list("input.txt" "--verbose")` です。ソースの先頭の `#!` の行はコメントなので (D50)、`#!/usr/bin/env -S rana run` で始めたファイルは、実行できる属性を付ければ直接実行できます (`./tool.rncl input.txt`)。

**終了コード (D49)**

| 終了コード | 意味 |
|---|---|
| 0 | 正常に終わった |
| 1 | `io.exit n` の `n` が 0〜255 の外だった。`rana test` でテストの失敗があった (D57) |
| 2 | 検査の段階のエラーで実行しなかった (構文エラー、型エラー、`#case` の漏れ、拡張のモジュールが読めないなど)。コマンドラインの誤りとソースのファイルが読めない場合も 2 |
| 3 | 実行時の失敗で止まった (メモリが足りない、値が自分自身の結果を必要とする、拡張の中の trap など)。`rana test` でテストの評価の途中に実行時の失敗が起きた (ほかのテストは最後まで評価して結果を表示する。テストの失敗より優先する、D57) |
| `n` | `io.exit n` (0〜255) |

## 道具 (仕様の外)

### rana fmt

```bash
rana fmt main.rncl lib.rncl
```

```bash
rana fmt --check *.rncl
```

| 使い方 | 内容 |
|---|---|
| `rana fmt FILE...` | ファイルを整形して書き換える |
| `rana fmt` | 標準入力を整形して標準出力に出す |
| `--check` | 書き換えない。整形が要るファイルの名前を出し、終了コード 1 (要らなければ 0、構文エラーは 2) |
| `--no-break` | 並列の要素の改行を足さない (元の改行の位置で揃えるだけ) |

規則 (`src/fmt.ml`):
- トークンの間の空白は 1 つにする。`(` の直後と `)` の直前には空白を置かない。改行は元のソースのものを保ち (空行は 1 つまで)、改行した後の字下げは、括弧を開いた行の字下げ + 2。行の先頭の `)` は、括弧を開いた行の字下げに揃える。
- 並列の要素を持つ構文糖 (`#case` のアーム、`#pipe` `#pipef` `#then` `#io` の段、`#list` `#array` `#set` `#bytes` の要素、`#map` の組、`#new` `#copy` のフィールド、`#sum` のコンストラクタ) は、要素が 2 つ以上なら 1 要素ずつ改行し、2 つ目以降を最初の要素の列に揃える。`#case` の値、`#new` のコンストラクタ、`#copy` の元の値、`#sum` の型の名前は最初の要素と同じ行に置く。
- 列の幅は書記素クラスタごとに数え、East_Asian_Width が W か F の文字を含むものを 2 とする (表は `tools/gen_unicode.py` で Unicode 18.0 の `EastAsianWidth.txt` から生成)。
- コメントはすべて保つ。行末のコメントの前の空白の数も保つ。行末のコメントの後ろは必ず改行する。先頭の BOM と `#!` の行はそのまま。
- トークンの並びと `#名前(` の形は変えないので、構文木は変わらない。`tests/fmt_test.ml` が、試験のソース、例、プレリュード、仕様 (`docs/spec.typ`) のコードの例のすべてで、構文木が変わらないことと、2 回整形しても同じこと (冪等) を確かめる。

- 長い行は折り返しません。改行を足すのは、上の並列の要素だけです。行の長さの上限の設定はありません。
- 設定は `--check` と `--no-break` だけです (字下げの幅は 2 で固定)。

編集器から使うとき (Helix の `formatter` など) は、ファイルの名前を付けずに呼びます。標準入力を整形して標準出力に出します。構文エラーのあるソースは整形せず、標準出力に何も出さず、終了コード 2 で終わります。

制限:
- 改行は LF にします (CRLF は LF になる)。タブは空白にします。
- 行末のコメントの後ろの空白は消します。
- `#bytes` の要素も 1 要素ずつ改行します (`--no-break` を付けると元の改行の位置のまま)。

### rana lsp

```bash
rana lsp
```

標準入出力で話す LSP (Language Server Protocol) のサーバーです。JSON-RPC と JSON の読み書きは自前で持ちます (`bin/lsp.ml`、`bin/json.ml`。依存のライブラリを増やさないため)。文面はすべて英語です。

| 機能 | 内容 |
|---|---|
| 診断 (`textDocument/publishDiagnostics`) | 開いたときと変えたときに検査し、エラーと警告を出す。`code` は診断の番号 (`E0447` など)、`severity` はエラーが 1、警告が 2、`source` は `rana` |
| hover | 名前の型と、定義の直前の `;;;` の説明 |
| 定義への移動 | 名前空間の名前 (別のファイルを含む。`#as` の別名を通す)、式の中の束縛、`#case` のパターンの変数、ラムダの名前付きの引数。初期環境の名前は `null` |
| 補完 | その位置で見える名前 (式の中の束縛、同じ名前空間の名前、名前空間の名前、初期環境の名前)。`list.` のように `.` で終わると、その名前空間の名前 (`#as` の別名を含む)。初期環境の名前と名前空間の名前には型を付ける |
| 整形 (`textDocument/formatting`) | `rana fmt` と同じ結果。構文エラーなら `null` |

- 読み込み: 開いたファイルから上のフォルダへ、`proj.rncl` か `main.rncl` のあるフォルダを探します。見つかり、ファイルがそのプロジェクトのファイル (`rana check` が読むファイル) なら、プロジェクトのモードでプロジェクト全体を検査します。そうでなければ、単独のソースのモードでそのファイルだけを検査します。
- 保存していない変更 (編集器のバッファの内容) を検査に使います。
- 変更が続く間は検査しません。最後の変更から 0.3 秒、次の入力がなければ検査します (`--delay 秒` で変えられる。hover、定義への移動、補完の前には、待たずに検査する)。
- 構文エラーで読めないときは、前に検査できたときの情報で hover と補完に答えます。
- 環境変数 `RANA_LSP_LOG` を設定すると、検査にかかった時間を標準エラー出力に出します。

速さ (1 万行の単独のソース): `rana check` は 0.31 秒。`rana lsp` は 1 回の変更の検査に 0.37〜0.5 秒、hover は 1 ミリ秒、補完は 39 ミリ秒 (2565 個)。

### rana repl

```bash
rlwrap rana repl
```

入力を `#ns(main ...)` に包んで評価し、結果を表示します (行の編集と履歴は `rlwrap` などを使ってください)。

- `名前 : 式` (`,` で区切って複数書ける) と `#sum(...)` は定義として覚え、後の入力で使えます。同じ名前を定義し直すと、前の定義を含む入力を捨てます。型の宣言と実装は 1 つの入力にまとめて書きます。
- それ以外の入力は式として `main.main` にして評価します。型が `Io` なら実行します。
- 括弧と文字列が閉じるまで、または行が `,` で終わる間は、続きの行 (`....>`) を読みます。
- `:type 式` で型、`:defs` で覚えている定義、`:reset` で定義を捨てる、`:quit` (または入力の終わり) で終わります。
- エラーの位置は、包んだ後のソース (`<repl>`) の行と列です。

```
rana> sq : \ Num , * %1 %1
;; sq
rana> sq 12
144
rana> sq 1/3
1/9
rana> :type sq
-> Num Num
```

### rana doc

```bash
rana doc geo.rncl > geo.md
```

```bash
rana doc --prelude
```

定義の直前の行に続けて書いた `;;;` のコメントを、定義の名前と型 (`rana check` と同じ表示) と一緒に Markdown で出します。ファイルを指定しなければ、起動したフォルダのソースを読みます。`#sum` はコンストラクタの型も出します。`_` で始まる外に見せない名前は `--with-private` を付けたときだけ出します。`main.main` のないソース (ライブラリ) も読めます。`--prelude` はプレリュードの名前と型を出します (プレリュードにはまだ `;;;` の説明を書いていません)。

### 編集器

tree-sitter の文法とクエリ (強調表示、字下げ、テキストオブジェクト、局所的な名前) は [rei78-4e/tree-sitter-ranuncula](https://github.com/rei78-4e/tree-sitter-ranuncula) にあります。`rana` は `PATH` に置いてください。

#### Helix

`~/.config/helix/languages.toml` に次を足します。文法を取ってくる手順とクエリの置き方は、tree-sitter-ranuncula の README にあります。

```toml
[language-server.rana]
command = "rana"
args = ["lsp"]

[[language]]
name = "ranuncula"
scope = "source.ranuncula"
file-types = ["rncl"]
comment-token = ";;"
roots = ["proj.rncl", "main.rncl"]
indent = { tab-width = 2, unit = "  " }
grammar = "ranuncula"
language-servers = ["rana"]
formatter = { command = "rana", args = ["fmt"] }

[[grammar]]
name = "ranuncula"
source = { git = "https://github.com/rei78-4e/tree-sitter-ranuncula", rev = "main" }
```

#### Emacs (eglot)

eglot は Emacs 29 から標準です。`init.el` に次を足します。

```elisp
(define-derived-mode ranuncula-mode prog-mode "Ranuncula"
  (setq-local comment-start ";; "))
(add-to-list 'auto-mode-alist '("\\.rncl\\'" . ranuncula-mode))
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs '(ranuncula-mode "rana" "lsp")))
(add-hook 'ranuncula-mode-hook #'eglot-ensure)
```

整形は `M-x eglot-format-buffer` です。

#### VS Code

VS Code には、設定だけで任意の LSP のサーバーを使う標準の方法がありません。このリポジトリの `editors/vscode/` に、`rana lsp` を起動するだけの最小の拡張 ([vscode-languageclient](https://code.visualstudio.com/api/language-extensions/language-server-extension-guide) を使う) を置いています。

```bash
cd editors/vscode
```

```bash
npm install
```

```bash
npx @vscode/vsce package --allow-missing-repository
```

```bash
code --install-extension rana-ranuncula-0.27.2.vsix
```

`rana` が `PATH` にないときは、設定 `ranuncula.ranaPath` に実行ファイルの場所を書きます。整形は「ドキュメントのフォーマット」です。強調表示はありません (TextMate の文法を持たないため)。

ほかに、汎用の LSP のクライアントの拡張 ([vscode-glspc](https://github.com/llllvvuu/vscode-glspc)、[vscode-lsp-config](https://github.com/pepebecker/vscode-lsp-config)) で、コマンド `rana`、引数 `lsp` を設定して使う方法もあります。

## ブラウザ版

playground が読み込む wasm 版です。wasm_of_ocaml で作り、ES モジュール `rana.js` の default export から使います。

```js
import rana from "./rana.js";
const r = rana.run(source, { stdin: "", args: [], maxMemoryBytes: 256 * 1024 * 1024 });
// r = { events: [{ stream: "out" | "err", text }], exitCode, value, diagnostics }
```

| 関数 | 結果 |
|---|---|
| `run(source, { stdin, args, maxMemoryBytes })` | `{ events, exitCode, value, diagnostics }`。`value` は `main.main` が `Io` でない場合の表示、`Io` なら `null` |
| `check(source)` | `{ diagnostics }` |
| `test(source)` | `{ results: [{ name, pass, message }], exitCode, diagnostics }` |
| `tokenize(source)` | `[{ from, to, kind }]`。kind は comment、doc-comment、string、escape、number、type、sugar、positional、wildcard、private、identifier、symbol。負の数のリテラル (`-3`、`~3`) は number、`-x` と `-` は identifier。`#map`、`#set`、`#bytes`、`#fmt` は sugar。分数 (`1/3`) と接尾辞 `f` の `Float` (`0.1f`) は number。`#fmt("...")` の文字列の中の `{` と `}` は sugar、`{{` と `}}` は escape、`{名前}` の名前は名前の kind (identifier、positional など) |
| `version`、`specVersion` | `"0.27.2"`、`"Draft 0.27"` |

- 診断は `{ severity: "error" | "warning", message, from, to, code }`。`code` は番号 (`E0447` など。0.27、D65 で追加。ほかの項目は変えていない)。`message` は `種類 [番号]: 文面` の形で、文面は英語だけ (0.27.1)。位置はソースの先頭からの UTF-16 のコード単位。位置のない診断 (実行時エラー) は `from` と `to` が 0。
- ソースは1つだけで、名前は `main.rncl` として扱います (`#project` も読みます)。
- 文字コード: ソースに対になっていないサロゲートがあれば、その位置で構文エラーにします (置き換えない。N43)。`args` と `stdin` の対になっていないサロゲートは、1つを U+FFFD 1つにします (N44)。`tokenize` だけは止まらないように置き換えてから切り分けます。
- 入出力: `io.print`、`io.println`、`io.eprint`、`debug.trace` (D62。stream は `"err"`) は `events` に積みます。`io.read-line` と `io.read-all` は `stdin` を (`io.read-line` は行の終わりの `\n` か `\r\n` だけを取り除き、後ろに `\n` がない `\r` は残す。0.27、N80)、`io.read-all-bytes` は `stdin` を UTF-8 にしたバイト列を、`io.args` は `args` を読みます。`io.exit` は実行を止めて `exitCode` を返します。`io.now` は `Date.now`、`io.monotonic` は `performance.now`、`io.seed` は `crypto.getRandomValues` を使います。`io.read-file`、`io.write-file`、`io.read-bytes`、`io.write-bytes`、`io.list-dir`、`io.run`、`io.remove-file`、`io.make-dir`、`io.real-path`、`io.glob` は `err (io-error ...)`、`io.current-dir` は `"/"`、`io.exists?`、`io.file?`、`io.dir?` は `false`、`io.env` は `none` です。`exitCode` はネイティブ版の終了コードと同じです (検査の段階のエラーは 2、実行時の失敗は 3、D49)。`test` の結果にも `exitCode` があります (D57)。
- 拡張: import を持つモジュール (WASI など) は読み込みの段階でエラーです。ファイルを読めないので、`#extern` で使えるのは正規表現の標準の拡張 (`regex.wasm`) だけです。
- メモリの上限 (`maxMemoryBytes`、既定 256MB): JS のヒープの使用量で確かめます (Node.js は `process.memoryUsage().heapUsed`、Chrome の画面のスレッドは `performance.memory`)。使用量には回収されていないゴミも入るので、実行を始めたときの使用量を足した値を上限とし、8 回続けて (評価の 65536 歩ごとに確かめる) 超えた場合に「メモリが足りません」で終えます。使用量を測れない環境 (ブラウザの Worker) では、評価のスタックの深さ (1 段 512 バイトとする) で見積もります。この場合、深い再帰は止まりますが、スタックを使わずに大きなデータを作るプログラムは止まりません。
- 実行のメモリの基準の使用量は、型検査が終わって評価を始めるときに取ります (検査のゴミを実行の分に数えないため)。
- 入れ子の深すぎる式 (数千段の括弧、`#pipe` など) で wasm のスタックが溢れた場合 (RangeError) は、例外にせず番号 `E0601` (処理系の限界: 式の入れ子が深すぎる) の診断を返します。その後も API はそのまま使えます。
- 同期の `WebAssembly.Module` で拡張を読み込むので、Worker の中で動かす前提です。

作り方と試験 (OCaml 4.14、dune 3.20 以降、js_of_ocaml と js_of_ocaml-ppx と wasm_of_ocaml-compiler 6.5.0、zarith、binaryen、Node.js 22 以降):

```bash
sh browser/build.sh dist
```

```bash
sh browser/test.sh dist
```

出力は `rana.js`、`rana_web.js` (wasm_of_ocaml の読み込み用の JS)、`code-*.wasm` (本体)、`regex.wasm`。Rana のリリースのタグ (`rana-v0.27.2` の形。仕様 D47: Rana の版は仕様の版 0.27 に修正の回数を付けたもの) を push すると、CI (`.github/workflows/browser.yml`) がこれらを作り、試験し、GitHub のリリースに添付します。

ネイティブ版と同じソースから作り、環境に依存する部分 (`src/platform/`) だけを差し替えます。ブラウザ版の多倍長整数は [ocaml-wasm/zarith_stubs_js](https://github.com/ocaml-wasm/zarith_stubs_js) の `wasm-latest` ブランチ (コミットを固定して `browser/vendor/` に取り込んだもの) で、`int` は 31 ビットです。

## 構成

| ファイル | 内容 |
|---|---|
| `src/msg/` | 診断と実行時の失敗の文面 (0.27、D65)。`msg.ml` の `Msg.p` が番号と文面を組にする。`messages.tsv` (番号、文面、分類) は一覧で、`tools/gen_messages.py` がソースとの一致を確かめる |
| `src/lexer.ml` | 字句解析 (仕様「字句規則」。範囲のコメントと `;;;` を含む) |
| `src/numlit.ml` | 数値リテラルの形 (10 進数、16 進数、2 進数、桁の区切り、指数表記、分数、接尾辞 `f`)。字句解析と `text.to-num` が共有する |
| `src/num.ml`、`src/rat.ml` | `Num` (正確な有理数。D61) の計算: 切り捨て、床、丸め、ユークリッド除算、累乗、`show` の形、`num.to-fixed`、正しく丸めた `num.to-float`。`rat.ml` は Z の上の有理数 (約分済み、分母は正) |
| `src/xoshiro.ml` | 乱数の生成器 xoshiro256\*\* と SplitMix64、`random.int` の棄却の手順 (仕様「乱数」) |
| `src/parser.ml` | 構文解析。`,` の対応規則は再帰下降でそのまま実現 (仕様「文法」) |
| `src/desugar.ml` | 構文の段階の構文糖の展開 (`#list` `#array` `#map` `#set` `#bytes` `#fmt` `#pipe` `#pipef` `#then` `#io` `#re` `#( )` `#sum` `#derive` `#deprecated` `#extern` と名前空間 `#ns`) と、`#as` の別名の置き換え (仕様「構文糖」) |
| `src/types.ml` | 型の表現・単一化 (巻き戻し可能)・一般化 |
| `src/checker.ml` | 名前空間と名前の探索、名前の解決の段階の構文糖の展開 (`#case` `#new` `#copy`、束縛での分解、漏れと届かないアームの検査)、宣言と実装の判別、型推論、型による実装の選択 (孤児の判定を含む)、辞書渡しへの変換、中間表現の生成 |
| `src/runtime.ml` | 中間表現と call-by-need 評価器。継続を自前の配列のスタックに積む (変数は「何枠外側の何番目」で参照) |
| `src/io_exec.ml` | `main.main` の `Io` の値を解釈して入出力を実行する |
| `src/extern.ml` | wasm の拡張の値の受け渡し (仕様「受け渡しの形」)、`#extern` の関数の値、標準の拡張 (正規表現) の関数 `regex.*` |
| `src/highlight.ml` | 強調表示のための字句の切り分け (ブラウザ版の `tokenize`。エラーで止まらない) |
| `src/fmt.ml` | `rana fmt` の整形 |
| `src/pathfns.ml` | `path.*` と `io.glob` のパターンの照合 (D51) |
| `src/platform/` | 環境に依存する部分の差し替え口 (dune の virtual library `rana_platform`)。`wasm.mli` (拡張の読み込みと呼び出し) と `sysio.mli` (時計、乱数、環境変数、ファイル、`io.run`、メモリの使用量) |
| `src/platform/native/` | ネイティブ版の実装。`wasm.ml` と `wasm_stubs.c` (`wasmhost` を呼ぶ C のスタブ)、`sysio.ml` (Unix)、`sys_stubs.c` (`io.monotonic` の時計)。正規表現の標準の拡張を埋め込む |
| `src/platform/browser/` | ブラウザ版の実装。拡張は JS の WebAssembly API、入出力は playground との取り決めのとおり |
| `browser/` | ブラウザ版 (wasm_of_ocaml) の入口 `rana_web.ml`、ES モジュール `rana.js`、`build.sh`、`test.sh`、Node.js で動かす試験 (`browser/test/`)、多倍長整数のための `vendor/zarith_stubs_js` |
| `wasmhost/` | wasmtime と wasmtime-wasi (WASI 0.1) を包み、モジュールの読み込みと関数の呼び出しを C の関数として公開する Rust のライブラリ |
| `stdext/regex/`、`stdext/regex.wasm` | 標準の拡張: 正規表現 (Rust の `regex` を包んだ wasm32 のモジュール)。`regex.wasm` はビルド時に Rana に埋め込む。`stdext/build.sh` で作り直す |
| `tests/ext/` | テスト用の wasm のモジュールのソース (`tests/ext/build.sh` で `tests/cases/wasm_modules/` に作る) |
| `src/prims.ml` | 組み込み関数 (`num.add` など、private API) と入出力の処理 |
| `src/grapheme.ml` | 書記素クラスタへの分割 (UAX #29) |
| `src/unicode_data.ml` | Unicode 18.0 の文字属性の表 (生成ファイル。`tools/gen_unicode.py` で作る) |
| `src/prelude.rncl` | プレリュード (標準の型、演算子、`show`、テスト。Ranuncula で記述、ビルド時に埋め込み) |
| `src/printer.ml` | 最後の式の値を型にもとづいて表示 |
| `src/driver.ml` | 全体の流れ、読み込むソースと `#project`、テストの実行、メモリの上限と GC の設定 |
| `bin/rana.ml` | コマンドライン (`rana`) |
| `bin/tools.ml` | 道具のコマンド (`rana fmt`、`rana repl`、`rana doc`) |
| `bin/lsp.ml`、`bin/json.ml` | `rana lsp` (LSP のサーバー) と、そのための JSON |
| `editors/vscode/` | `rana lsp` を使う VS Code の最小の拡張 |
| `tests/run_tests.ml` | `tests/cases/*.rncl` を実行して期待する結果と照合する |
| `tests/fmt_test.ml` | `rana fmt` の期待する結果 (`tests/fmt/`)、構文木が変わらないこと、冪等 |
| `tests/lsp_test.ml` | `rana lsp` (初期化、診断、hover、定義への移動、補完、整形) |
| `tests/cli_test.ml` | コマンドライン (終了コード、`io.args`、`fmt`、`repl`、`doc`) |
| `tests/random_test.ml` | 乱数の生成器を、公開されている参照の値 (xoshiro256\*\*、SplitMix64) と比べる |
| `tests/grapheme_test.ml` | Unicode 18.0 の公式の試験データ `tests/unicode/GraphemeBreakTest.txt` の全件で書記素の分割を確かめる |

## 実装の要点

### プログラムの検査の段階
プレリュードは束縛の並びとして順に検査します。利用者のソースは次の段階で検査します。

2. 名前空間の木を作る。型の定義をすべて登録してから中身を変換する (`Sum` どうしの相互参照を許し、別名の循環はエラー)。
1. 起動の対象のファイルが1つだけで、先頭が束縛 (`名前 :` や `#sum` など) なら、全体を名前空間 `main` の中身として読む (単独ファイルのモード、0.26 A-3)。そのソースに `#ns` や `#project` があればエラー。フォルダを指定した場合と `#project` で読む場合は、各ソースに `#ns` が要る。
3. 段階 A (判別): 名前空間を外側から順に見て、名前の解決の段階の構文糖を展開し、各束縛が宣言・実装の追加・名前の定義のどれかを、書かれた型 (型注釈とラムダの型の並び) だけで決める。重複はエラー、実装を持つ名前を隠すと警告。名前空間の直下の定義が初期環境の値や型の名前を隠すときも警告する (0.26 A-4)。言語の核の型の名前 (`Type` `Num` `Float` `Text` `Bytes` `Array` `Io` `->` `Sum` `Fields`) は定義できない。実装は孤児かどうかを判定し、プログラム全体の集まり (孤児なら `m.N` の集まり) に登録する。重なりはエラー。
4. 段階 C (本検査): 注釈のない定義を、互いに参照するまとまり (強連結成分) ごとに依存先から推論し、注釈付きの定義と実装を検査する。実装の選択と辞書渡しを含む。前方参照する多相関数や、互いに使う実装の辞書引数が変わらなくなるまで繰り返す (不動点)。

### 直和型
`Sum` で定義した型は名前で区別される型で、関数型とは常に別の型です。直和型の値を関数適用の先頭に置いたときだけ、Scott 符号化の形 `-> r (-> a r) r` に1段展開します (r は展開ごとに新しい型変数)。

- 関数適用の先頭の型が未定なら、場合分けか関数呼び出しかの判断を保留し、定義の推論の終わりまで決まらなければ関数型にします。
- 注釈と照らし合わせるとき (`unify_check`) だけ、注釈の中の直和型を展開した r を剛性型変数として、関数型の値を直和型の値として検査します。

### 宣言と実装の判別
本体の推論の結果は使いません。定義の続かない型注釈は宣言です。宣言の型 D が決まっている名前の定義は、注釈が D を真に具体化していればその型の実装、注釈がないか D と同じなら、ラムダの型の並びを D の引数の型と照らし合わせます (`_` だけの位置は決まらない、型の内側の `_` は新しい型変数、小文字の名前は名前付きの型変数)。D の型変数がすべて決まり、1つ以上が具体的な型なら実装、そうでなければ名前の定義です。宣言がなく、型変数を含む注釈の後に続く定義がすべて実装になる場合は、注釈が宣言になります。実装の型の型変数は、本体全体で固定の型 (剛性型変数) として検査します。

### 名前の解決の段階の構文糖
`#case` は、アームを上から順に試す式に展開します。場合分けする値は内部名に一度だけ束縛し、パターンにコンストラクタがあればその型 (型引数は `_`) の注釈を付けます。失敗したときの続き (次のアーム) は遅延評価の束縛にします。展開で挿入した `\` は内部の枠として扱い、利用者の `%n` は利用者が書いた一番内側の `\` を指します。漏れと届かないアームは、パターンの行列による判定 (有用性の判定) で調べ、漏れの例を示します。束縛での分解は、変数ごとに、使われたときに右辺から取り出す束縛に展開します。

### 多相再帰
型注釈のある関数の本体の中の自分自身は、注釈の型を持つ名前として参照ごとに型変数を新しくして扱います。必要な辞書引数は、段階 C の不動点の前の繰り返しの結果を使います。型注釈のない関数は単相の再帰です。

### 順序
`<` `>` `<=` `>=` `min` `max` はプレリュードの普通の関数で、実装を持つ名前 `partial-compare` と `compare` を使います。`#derive(T <)` は両方の実装を作り、`compare` は、段階 A の後で具体的なフィールドの型がすべて `compare` の実装を持つか調べ、持たなければ取り除きます。`list.sort` は安定な併合ソートです。

### 型による実装の選択
- 名前の出現ごとに制約を記録し、定義の終わりに解決します。必要な型 (宣言の型変数に当てはまる型) の先頭がすべて型の名前か `->` なら、型変数が残っていてもその場で実装を選び、型変数の分の辞書だけを受け取ります (文脈の簡約)。どれか1つでも先頭が型変数の制約は、トップレベル定義の辞書引数に回します (辞書渡し)。そのとき必要な型がどの実装の型とも単一化できなければエラーです。`check` で `;; 必要な実装:` として表示されます。
- 実装は名前に付き、プログラム全体で1つの集まりです (孤児の実装を除く)。
- 実装の本体の中では、同じ名前をどの型で使ってもよく、同じ型での使用は自分への再帰呼び出しになります。辞書引数を受け取る実装の本体は `Guard` で包み、同じ実装を同じ辞書で評価している途中にもう一度評価に入ると「評価がそれ自身の値を必要としています」で止めます (0.26 B-1。辞書は物理的な同一性で比べる)。互いに使う実装の辞書引数は、段階 C の不動点で決まります。

### 構文糖
構文解析の後、型検査の前に構文木を書き換えます。挿入する名前 (`cons` `nil` `array.of-list` `result.then`、`#derive` が使う `=` `show` など) は、利用者が書けない内部名 `#prelude.名前` で表し、初期環境の定義を引きます。`#sum` と `#derive` が作るコードの値の名前も `#f1` などの内部名です。プレリュードの中だけは `#名前` の形の内部名 (`#show-field` など) を書けます。`show` の括弧の規則 (0.26 C-4: フィールドの結果が1つの atom として読めなければ囲む) は `#show-field` が実装します。結果を字句解析し、1つのトークン、全体を囲む `( ... )`、全体にわたる `#名前(...)` のどれかで、かつ構文解析できるものを1つの atom とみなします。`Text` の `show` は `\"` `\\` `\n` `\t` `\r` をエスケープし、見えない文字 (空白、U+200D、U+FE0F、タグ文字を除く) を `\u{...}` で書きます (C-3)。

### 名前の探索
`.` を含む名前 `a.b.c` は、最初の部分 `a` を名前空間の名前として今の名前空間から外側へ (root まで) 探し、見つかった名前空間から残りを辿ります (同じ名前空間の中の `rect.name` も引ける)。見つかった名前空間に残りがなければエラーで、外側の同じ名前の名前空間 (初期環境の `num` など) には戻りません。利用者の名前空間に `a` がなければ初期環境の名前空間を探します。`#as` の別名は構文の段階で `#root.完全な名前` (初期環境の名前空間なら `#prelude.名前`) に置き換えます。`_` で始まる名前は、`.` を含む名前で名前空間の外から引いた場合にエラーにします。

### 初期環境の名前空間
`num.add` などは、初期環境の名前空間 `num` `float` `text` `bytes` `array` `list` `maybe` `result` `math` `io` `path` `random` `regex` `debug` `test` `run` `pair` `map` `set` の中の名前として扱います。root に同じ名前の利用者の名前空間があればそちらを優先して警告を出し、初期環境の同じ名前空間の名前 (組み込み関数を含む) は利用者のプログラムから見えなくなります。プレリュードと構文糖が挿入する名前は、初期環境を指し続けます。

Rana は、仕様にない独自の名前を初期環境に置いていません (D56。0.21 で初期環境の名前をすべて仕様と照らし合わせた。独自の名前を足すときは名前空間 `rana` に置く)。プレリュードの中で使う補助の定義と組み込み関数は、`#` で始まる内部名 (`#list-sum`、`#float.nan` など) で、利用者のプログラムからは書けません。

### 評価器 (仕様「評価」)
引数はサンクとして渡す遅延評価 (call-by-need) です。評価器は「この後に何をするか」(継続のフレーム) を OCaml のスタックではなく自前の配列に積み、足りなくなったらフィボナッチ数列の次の大きさの配列に写して伸ばします。そのため OS のスタックの大きさ (8MB など) に関係なく、末尾でない再帰の深さは使えるメモリだけで決まります。上限に達すると「メモリが足りません」で止まります。

- 関数適用はフレームを積まずに本体へ移ります。
- サンクを評価するときは、値を保存する更新フレームを積みます。積む直前のフレームが更新フレームなら、新しいサンクを直前のサンクへの転送にして積みません。`#case` や、`Bool` などの直和型の値を先頭に置いた場合分けで選ばれたアームの評価は外側のサンクの値そのものなので、意味を変えずに一定の記憶で末尾の位置を評価できます。
- 組み込み関数は、正格な引数を評価器が先に評価してから呼びます。`strict a b` は `a` を評価してから `b` を末尾の位置で評価します。
- `list.sum` と `list.product` は実装を持つ名前で、`Num`、`Float`、`Text` (`sum` だけ) の実装があります (0.26 C-8)。
- 評価が失敗したときは、評価中だったサンクを元に戻します (テストの実行で、失敗したテストが後のテストに影響しないため)。

### 入出力
`Io a` の値は、`io.pure`、`io.then`、`io.all` と、処理 (`action`: 名前と、実行する関数) を持つ `IoAct` からなる説明です。`io.println` などは `IoAct` を返すだけで何も起こしません。`main.main` の型が `Io` のとき、`src/io_exec.ml` が値を先頭から解釈し、続きをリストに積みながら実行します (`io.then` の繰り返しも一定の記憶)。新しい種類の処理 (外部の関数の呼び出しなど) は、`IoAct` を返す組み込み関数を足すだけで、解釈する側を変えずに加えられます。

### wasm の拡張 (仕様「拡張」)
`#extern(名前 (型) "ファイル" "関数名")` は、構文の段階で内部名 `#extern:番号` の定義に展開し、型検査の段階で次を確かめてから、組み込み関数と同じ形の値にします。

- 型は具体的な関数型で、引数と返り値は `Num` `Bytes` `Float` `Text` と `#sum` の型だけ (再帰する型は、受け渡しの形の型を循環させて表す)。`Io` は返り値の一番外側だけ。
- モジュールを wasmtime で読み込み、受け渡しの形の版 (`ranuncula_abi_version : () -> i32` の結果) が 2 か (D55。0.23 で版 2)、import が WASI 0.1 (`wasi_snapshot_preview1`) だけか、import があれば返り値が `Io` か、関数と `alloc` を公開しているかを確かめる。版は、そのためだけに作るインスタンス (`_initialize` は呼ばず、import は呼ぶと trap になる関数で埋める) で読む。公開していないモジュールと、2 以外を返すモジュール (0.22 までの版 1 を含む) は読み込みの段階のエラー (終了コード 2)。標準の拡張 `stdext/regex.wasm` と試験用の拡張 (`tests/ext`) も、この関数を公開する。拡張の作者向けのライブラリは、まだない (拡張は `#[no_mangle] pub extern "C" fn ranuncula_abi_version() -> i32 { 2 }` を自分で書く)。

受け渡しの形 (版 2。数はすべてリトルエンディアン。仕様「受け渡しの形」):

| 型 | 形 |
|---|---|
| `Num` | 符号の 1 バイト (0 は 0 以上、1 は負)、分子の絶対値のバイト数 (u32)、分子の絶対値のバイト列 (下位から)、分母のバイト数 (u32)、分母のバイト列 (下位から)。約分した形で、分母は 1 以上。整数は分母を `01 00 00 00 01` (長さ 1、値 1) にする |
| `Bytes` | バイト数 (u32) と、そのままのバイト列 |
| `Float` | IEEE 754 倍精度の 8 バイト |
| `Text` | バイト数 (u32) と UTF-8 のバイト列 |
| `#sum` の型 | コンストラクタの番号 (u32) と、各フィールドの値 |

Rana はモジュールから受け取った `Num` の分母が 0 なら型に合わない結果 (実行時の失敗) とし、約分していなければ約分します。

版 1 (0.22 まで) からの移行: `Num` (旧 `Int`) を返す関数は、分子の後ろに分母を足し、`ranuncula_abi_version` の結果を 2 にします。`Num` を受け取る関数は、分子の後ろの分母を読みます (整数だけを受け付ける関数でも、分母が 1 であることを確かめてください)。

関数でない `Io a` の型 (例: `(Io Num)`) でも宣言でき、その `Io` を実行したときに、引数を空のバイト列にして呼びます。

値の書き出しと読み込みは自前のスタックで行うので、長いリストでも OCaml のスタックを使いません。`Io` なしで宣言した関数は、import を持たないモジュールなら呼ぶたびにインスタンスを作り直します。`Io` で宣言した関数と、import を持つモジュールの関数は、ファイルごとに1つのインスタンスを実行の間使い続けます (0.26 C-2。`Io` なしの関数が作るインスタンスとは別)。モジュールが `dealloc : (i32, i32) -> ()` を公開していれば、結果を読んだ後に引数と結果の場所を渡して呼びます (D-3)。モジュールが `_initialize` を公開していれば、インスタンスを作ったときに一度だけ呼びます (import を持たないモジュールでは作り直すたびに呼ぶ。N37)。trap と、型に合わない結果は実行時の失敗です。WASI の `proc_exit` は `io.exit` と同じく終了コードで終わります (wasmtime の `proc_exit` は 126 以上を trap にするので、Rana で置き換えている)。

### Num (正確な有理数。仕様「演算の規則」、D61)
`Num` の値は2つの形で持ちます。分母が 1 の数は `VInt` (zarith の `Z.t`) で、それ以外は `VRat` (`src/rat.ml` の分子と分母。約分済み、分母は 2 以上) です。計算の結果は `Runtime.num_v` が分母を見て形を選ぶので、同じ数はいつも同じ形です。

- 整数の速い道: `+` `-` `*` `num.quot` `mod` 比較などの組み込み関数は、両方が `VInt` なら `Z` のまま計算し、有理数の計算をしません。`/` は、整数どうしで割り切れれば `VInt` を返します。
- 位置の引数 (`list.get`、`text.get`、`array.get`、`array.set`、`text.slice`、`bytes.get`、`bytes.slice`) は、`VRat` なら範囲の外 (`none`) です。回数や個数の引数 (`list.take` など) は 0 の方向に切り捨てます (`list.take` などはプレリュードで内部名 `#num.trunc` を通す)。
- `^` の指数も 0 の方向に切り捨てます。指数に整数でない数のリテラルを書くと警告します (`^` が初期環境のものを指す場合)。指数の絶対値が 2^40 を超える累乗は「メモリが足りません」にします。
- `num.to-float` は、分子と分母から 64 ビットより多い商を整数で求め、余りを最下位の印 (sticky) にしてから `Float` に丸めるので、最も近い値 (ちょうど中間なら偶数側) になります。結果が非正規化数の範囲 (絶対値が 2^-1022 未満) なら、二重の丸めを避けるため、2^-1074 の倍数に直接丸めます。`float.to-num` は `Float` の正確な値です。
- `show` は、分母の素因数が 2 と 5 だけなら正確な小数、それ以外は分数の形です。
- `num.div` は正確な割り算 (`/` と同じ)、`num.quot` はユークリッド除算の商です (0.26 B-8)。
- `text.to-num` は、指数の絶対値が 1,000,000 を超える数を `err (out-of-range)` にします (A-8。仕様が認める処理系の上限)。

zarith の `Q` を使わないのは、ブラウザ版のリンクのためです (同梱の `zarith_stubs_js` との組み合わせを小さく保つ)。同梱の `zarith_stubs_js` の `wasm_z_cdiv` と `wasm_z_fdiv` は、JS にない関数を要求していて `Z.cdiv` (`math.ceil` が使う) を使うとリンクできなかったので、BigInt だけで書き直しています (`browser/vendor/zarith_stubs_js/README.md`)。

0.22 (`Int`) と 0.23 (`Num`) の速さ (ネイティブ版、100 万要素。交互に 5 回ずつ走らせた最小の時間):

| 処理 | 0.22 | 0.23 |
|---|---|---|
| `list.sum (list.range 1 1000000)` | 1.47 秒 | 1.25 秒 |
| `list.fold (\ _ _ , + %1 %2) 0 ...` | 0.85 秒 | 0.75 秒 |
| `list.sort` (100 万要素) | 6.16 秒 | 6.52 秒 |
| `fib 25` (再帰) | 0.33 秒 | 0.26 秒 |
| 300 万回のループ | 7.04 秒 | 7.01 秒 |
| 100 万個の `/ k 100` の和 (0.23 は正確な `Num`、0.22 は `Float`) | 1.45 秒 (`Float`) | 1.93 秒 (`Num`)、1.52 秒 (`Float`) |
| 1/1 から 1/3000 までの正確な和 (分母が大きくなる分数の計算) | — | 0.07 秒 |

### Bytes と debug.trace (D64、D62)
`Bytes` は組み込みの型で、値は OCaml の文字列 (`VBytes`) です。`#bytes(...)` は構文の段階で、要素が 0 以上 255 以下の整数のリテラルであることを確かめて `bytes.of-list #list(...)` に展開します。`=`、`show`、`partial-compare`、`compare` (辞書順) の実装を持ちます (`partial-compare` は 0.24 の N73)。`debug.trace msg x` は、評価されたときに `msg` と改行を標準エラー出力 (ブラウザ版は stream が `"err"` の出来事) に書き、`x` を末尾の位置で評価します。

### 正規表現
`Regex` は組み込みの型で、中身は確かめ済みのパターンの文字列です。`regex.*` は、Rana に埋め込んだ標準の拡張 `stdext/regex.wasm` の関数を、`#extern` と同じ受け渡しの形で呼びます。`#re("...")` は構文の段階で標準の拡張の `compile` を呼んで確かめます。標準の拡張との取り決め (モジュールの関数の名前 `compile` `matches` (`regex.matches?` にあたる) `find` `find_all` `groups` `named_groups` `replace` `split`、`Regex` はパターンの `Text`、`compile` は `Result Unit Text`) は仕様「正規表現」のとおりです。`named_groups` は名前の順の組のリストを返し、Rana が `Map Text Text` に変えます (D43)。

### Map と Set (仕様「Map」「Set」)
`Map` と `Set` は組み込みの型で、中身は OCaml で書いた重み平衡木 (Adams の方式、delta 3、ratio 2。`src/coll.ml`) です。節は大きさを持つので `map.size` と `set.size` は一定の時間です。中身の形は利用者のプログラムから見えません。キーを比べる関数 (`map.insert` など) は、プレリュードの包む関数が `compare` の実装を組み込み関数 (`#map.insert` など) に渡し、組み込み関数は評価器でそれを呼びます (N47: 比べない関数は `compare` を要求しない)。`compare` の実装が組み込み関数をそのまま呼ぶもの (`Num`、`Text`、`Bytes`) なら、評価器を通さずに呼びます。キーと要素は、木に入れる時点で弱頭部正規形まで評価し (N48)、値は遅延のまま持ちます。`map.map` の値は遅延です。`map.fold` と `set.fold` は、1段ごとに途中の値を弱頭部正規形まで評価します (N53)。`#map` と `#set` は構文の段階で `map.from-list` と `set.from-list` に展開し、同じ値のリテラルのキーと要素 (数値は値、文字列はエスケープを解いた中身で比べる) をエラーにします。

0.19.0 ではプレリュードに Ranuncula で書いていましたが、10 万件の挿入に 19 秒かかったので組み込みにしました (同じ処理で約 1.5 秒)。

### list.*、text.*、array.* (D46)
- `list.*`: よく使う関数 (`list.range` `length` `map` `filter` `reverse` `fold` `sort-by` と、`unique` `maximum` `minimum` の本体) は組み込み関数 (`src/coll.ml`)、残りはプレリュードの Ranuncula です。新しいリストを返す関数はすべて遅延して作ります (組み込みの関数も、残りの部分を「同じ組み込み関数を呼ぶ評価していないサンク」にする)。そのため `list.iterate` の無限のリストと組み合わせられます。すべての要素を見る関数は、OCaml のループか、途中の値を `strict` で評価する末尾の呼び出しで回るので、長さに比例するスタックを使いません。`list.fold` (と、それを使う `array.fold`) は、1段ごとに `f` の結果を弱頭部正規形まで評価します (N53。最初の値は、`f` が使わなければ評価しない)。`list.fold-right` は途中の値を遅延のままにします。`text.*` の文字列を探す関数 (`starts-with?` `ends-with?` `contains?` `index-of` `replace` `split`) は、一致をバイト列として探し、両端の位置が対象の書記素の境目にあるものだけを数えます (N51)。`list.sort-by` は安定なソートです。
- `list.sum` と `list.product` の空のリストの値は、プレリュードの `+` と `*` の実装の型 (`Num` `Float` `Text`) だけが持つ内部の実装を持つ名前 (`#list.sum-unit` `#list.product-unit`) で選びます。
- `text.*`: すべて組み込み関数 (`src/textfns.ml`) です。位置と長さは書記素で数えます。`text.upper` と `text.lower` は Unicode 18.0 の Simple_Case_Mapping の表 (`tools/gen_unicode.py` で生成) を使います。
- `array.*`: プレリュードで、リストに変えて `list.*` で計算します (`array.length` と `array.get` は組み込み)。

### display と #fmt
`display` は、`Text` はそのまま、ほかのプレリュードの型は `show` と同じ文字列を返す実装を持ちます。`#derive(T display)` は `\ T , show %1` の実装を作ります。`#fmt("...")` は、構文の段階でソースの文字列リテラルを読み直し (`{` と `}` はソースの文字で判断し、`\u{7B}` はふつうの文字)、`text.concat` を左からつないだ式に展開します。エラーは文字列の中の位置で報告します。

### 大きな入力
字句解析、構文解析、構文糖の展開、型検査は、入力の大きさに比例したスタックを使いません。OCaml の `List.map` と `@` などは末尾再帰の版 (`src/tailrec/`) に置き換え、検査の名前の集まりはハッシュ表で引きます。要素の多い `#list` は 64 個ずつの組に分けて連結します。式の入れ子 (括弧、長い `#pipe` など) の深さには限界があり、溢れた場合は「処理系の限界: 式の入れ子が深すぎて検査できません」の構文エラーにします (ネイティブは `Stack_overflow`、ブラウザは RangeError を変換)。試験は `tests/large_test.ml` と `browser/test/large.mjs` (10 万行など)。

### 字句 (仕様「コメント」「数値リテラル」)
文字列の外の `;` から行末までがコメントです (D60。行の途中やトークンの途中の `;` も含む。`;` の数による区別はなく、範囲のコメントはない)。コメントは前後のトークンを区切るので、`;` は識別子に使えません。tokenize は `;;;` で始まるコメントを doc-comment、それ以外を comment として返します (`rana doc` が拾うコメント。道具の慣習で、仕様の意味には関わらない)。`-` または `~` の直後に数字が続くトークンは負の数のリテラルです (D45)。数字 (または `-` `~` に続く数字) で始まるトークンは、見えない文字や絵文字の部品の規則より数値リテラルの規則を優先します (N46)。ソースの先頭の BOM (U+FEFF) は1つだけ読み飛ばし、位置は BOM を含めて数えます (N45)。その後ろが `#!` なら、その行の終わりまでをコメントにします (D50。tokenize では comment)。識別子の中の見えない文字 (Cc、Cf、Zs、Zl、Zp と Default_Ignorable_Code_Point。絵文字の列の ZWJ、U+FE0F、タグ列は除く) はエラーにし、コードポイントを示します (D39)。数値リテラルは `src/numlit.ml` が読みます。接尾辞 `f` のないものはすべて `Num` (正確) で、`0.1` は 1/10、`1e3` は 1000、`1/3` は分数です (D61。分母が 0 の分数は構文エラー、`Num` の指数表記の指数は絶対値 1000000 までで、それより大きいものは処理系の限界のエラー)。`f` の付いたもの (`0.1f`) は `Float` で、strtod で最も近い値に丸めます (範囲を超えれば無限大、小さすぎれば 0)。16 進数の末尾の `f` は桁の数字です (`0x1f` は 31)。`Num` の `show` は整数、正確な小数 (`1.5`)、分数 (`1/3`) のどれかです。`Float` の `show` は元の値に戻せる最短の桁数に `f` を付けたもので、絶対値が `1e21` 以上か `1e-7` 未満なら指数表記 (`1.0e21f`、`-1.5e-8f`) です。`float.to-text` と `Float` の `display` は `f` を付けません。`show`、`num.to-text`、`float.to-text` は負の数を `-3`、`-1.5` の形で出します (D48)。`show` の負の無限大は `(~ inf)`、`float.to-text` の負の無限大は `"-inf"` です。

### 乱数
`Seed` は組み込みの型で、中身は xoshiro256\*\* の状態 (4 つの 64 ビットの値) です。`random.seed-of n` は `n mod 2^64` を SplitMix64 に与えて状態を作ります。`random.int` は仕様の手順 (64 ビットの値を `k` 個、最初のものを上位として並べ、`2^(64k)` 以下で最大の `n` の倍数以上なら取り直す) で決めます。`io.seed` は `/dev/urandom` の 32 バイトを状態にします。

### 文字列
長さと位置は書記素クラスタ (UAX #29、Unicode 18.0) で数えます。属性の表は npm パッケージ `@unicode/unicode-18.0.0` のデータから `tools/gen_unicode.py` で生成しました (パッケージのコードは実行せず、符号化された範囲だけを読む)。Unicode 18.0 の公式の試験データ (`tests/unicode/GraphemeBreakTest.txt`、853 件) をすべて通ります。

## 仕様で「処理系が定める」とされた事項

| 項目 | Rana |
|---|---|
| 読み込むソース | 仕様「読み込むソース」のとおり。拡張として `-e`。ファイルを指定した場合は、そのファイルだけを読み、その中の `#project` は無視して警告する (N56)。`-e` のソースの `#project` も無視して警告する |
| `show` を持たない値の表示 | 関数は `<function>`、直和型はコンストラクタの完全な名前、リストの形の型は `[1 2]` |
| メモリの上限 | 既定は物理メモリの半分 (分からなければ 4GB)。`--max-memory` か `RANA_MAX_MEMORY` で変える |
| 起動の対象のファイルの指定 (D49) | `rana run FILE` の `FILE`。プロジェクトのフォルダは `FILE` があるフォルダ。`-e` の場合は起動したフォルダ |
| WASI の import | wasmtime-wasi の preview1。標準入出力を引き継ぎ、カレントディレクトリを `.` として開く。引数と環境変数は `io.args` と `io.env` で見えるものと同じ (argv[0] は `#extern` に書いたモジュールのパス、UTF-8 として正しくない環境変数は渡さない。N41) |
| `Io` のない宣言のモジュールの状態を戻す方法 | 呼ぶたびにインスタンスを作り直す。結果は覚えない |
| どれがプログラムへの引数か (D49) | ファイル (または `-e SOURCE`、`--`) より後ろのすべて |
| `io.run` のプログラムの探し方 | `PATH` から探す (`execvp` と同じ)。シグナルで終わったプログラムの終了コードは 128 + OS のシグナル番号 (0.26 D-2) |
| `io-error` の説明 | パスと OS のエラーの説明 |
| `io.glob` | `*` は先頭の `.` にも合う。`**` はシンボリックリンクのフォルダの中には入らない。パターンに `*` がなければ、そのパスがあれば 1 つだけの結果 |
| `io.monotonic` の起点 | OS の `CLOCK_MONOTONIC` の起点 |
| `io.seed` の種 | `/dev/urandom` の 32 バイト (読めなければ時刻) |
| 実装の探索の深さの上限 | 64 |
| 警告の表示と抑制 | 標準エラー出力に出す。抑制する方法はまだない |
| `test.eq` の失敗の理由 | `説明: actual X, expected Y` (`X` と `Y` は `show` の結果) |
| テスト用のコマンド | `rana test`。結果は `ok   完全な名前` / `FAIL 完全な名前: 理由` と、最後に `;; tests: N, passed: M` |

## 仕様への問い

仕様に書かれていないこと、2通りに読めることは、再現プログラム付きの「仕様への問い」として仕様側に報告しています。決定が返ったものは `tests/cases/` (`qNN_*`、`nNN_*`、`v07_*`、`v08_*`、`v09_*`、`v11_*`、`v12_*`、`v13_*`、`v14_*`〜`v26_*` など) にテストとして追加しています。コマンドライン (終了コード、`rana test` の終了コード、`#project` の無視、`io.args`、プロジェクトのフォルダ、`#!` の行のファイルの直接実行) の試験は `tests/cli_test.ml` です。

テストの書き方:
- 1つのファイル、またはディレクトリ (プロジェクトのフォルダとして読み込む。期待する結果は `main.rncl` に書く)
- 指示の行は `;; ` (または `;;; `) で始める
- 先頭行の `;; expect: 値` (表示される値) か `;; error: 番号` (`E0447` の形。その番号のエラー)。番号の形でなければ、エラーの文面がその文字列を含むかを見る。1 行目にコードが要る試験では、2 行目以降に書いてよい
- `;; warning: 番号` (その警告が出る。番号の形でなければ文面で比べる)、`;; no-warning` (警告が出ない)
- `;; stdin-noeol` (標準入力の最後に改行を付けない)
- `;; mode: test` と `;; out: 行` の並び (テスト用のコマンドの出力)
- `;; out: 行` の並びは、`main.main` が `Io` のときの標準出力にも使う。`;; stdin: 行` の並びが標準入力になり、`io.exit` で終わると最後に `[exit N]` の行が付く

## 範囲外・未対応のもの

- 仕様で範囲外とされたもの (型を値として使うこと、暦とタイムゾーンなど)
- `Array` の永続ベクタ (現在は配列のコピーで O(n) 更新。意味は仕様どおり)

## 組み込み関数 (private API)

仕様「組み込み関数の一覧」のとおりです。処理の対象 (文字列や配列) は最後の引数です。

- 数 (正確な有理数。D61): `num.add sub mul div mod pow neg eq? lt? gt? le? ge? to-text to-float to-fixed checked-div checked-mod integer? numerator denominator` (`/` は内部名 `#num.divide`)
- 浮動小数点数: `float.add sub mul div mod pow neg eq? lt? gt? le? ge? to-text to-num total-compare to-fixed` (`nan` と `inf` はプレリュードの名前。D52 で `float.nan` と `float.inf` は消えた)
- 数学関数: `math.pow`。`math.abs floor ceil round round-away sqrt exp log sin cos tan` はプレリュードの実装を持つ名前で、`Num` と `Float` の実装を持つ (`Float` の計算は内部名 `#math.*`)
- 乱数: `random.seed-of int float`
- 入出力: `io.print println eprint read-line read-all read-all-bytes read-file write-file read-bytes write-bytes remove-file make-dir args exit run now monotonic seed env list-dir exists? file? dir? real-path current-dir glob pure then all`
- パス (D51): `path.join join-all split parent name stem extension with-name with-stem with-extension absolute? normalize relative-to under?` (`src/pathfns.ml`。文字列だけで計算し、ファイルシステムは見ない)
- 文字列: `text.concat length eq? lt? gt? le? ge? get slice code-points to-num join split lines words chars trim trim-start trim-end upper lower starts-with? ends-with? contains? index-of replace repeat reverse pad-start pad-end empty?`
- バイト列 (D64): `bytes.length get slice concat of-list to-list of-text to-text to-hex of-hex` (`=`、`show`、`compare` は内部名 `#bytes.*`)
- デバッグ (D62): `debug.trace`
- 配列: `array.empty push get set length of-list to-list` (ほかの `array.*` はプレリュード)
- リスト: `list.range length map filter reverse fold sort-by` (ほかの `list.*` はプレリュード)
- Map と Set: `map.empty singleton size to-list keys values map filter fold`、`set.empty singleton size to-list fold`、比べる関数は内部名 `#map.*` `#set.*` (プレリュードが `compare` を渡す)
