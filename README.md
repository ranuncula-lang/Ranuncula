# Ranuncula プロトタイプ処理系

言語仕様 Draft 0.1.1 (`docs/spec.typ`) のプロトタイプ処理系です。

## 使い方

OCaml 4.14 以上と dune 3 が必要です。外部ライブラリは使いません (標準の `unix` のみ)。
4.14.1 と 5.5.2 で動作を確認しています。

Nix を使う場合は、devshell に OCaml・dune・ocaml-lsp・ocamlformat・utop が入っています。

```bash
nix develop
```

```bash
nix build
```

Nix を使わない場合 (Ubuntu):

```bash
sudo apt-get install ocaml-nox ocaml-dune
```

```bash
dune build
```

```bash
dune exec rncl -- run examples/sample.rncl
```

```bash
dune exec rncl -- check examples/sample.rncl
```

```bash
dune exec rncl -- -e 'fact : -> Int Int , fact : \ _ , if (= %1 0) 1 (* %1 (fact (- %1 1))) , fact 20'
```

```bash
dune test
```

- `run`: 最後の式を評価して値を表示する (省略時もこれ)
- `check`: 実行せず、ユーザー定義の型 (実装・必要な辞書を含む) を表示する

## 実装言語

**OCaml (dune) で実装しています。**

- 代数的データ型とパターンマッチで、AST・型・中間表現を型安全に書ける
- 型検査器 (単一化、一般化) を書くのに向いている
- ネイティブコードで動くので速い (100 万要素のリストの合計で約 5 秒)

## 構成

| ファイル | 内容 |
|---|---|
| `src/lexer.ml` | 字句解析 (仕様 2 章) |
| `src/parser.ml` | 構文解析。`,` の対応規則は再帰下降でそのまま実現 (仕様 3 章) |
| `src/types.ml` | 型の表現・単一化 (巻き戻し可能)・一般化 |
| `src/checker.ml` | 型推論、型による実装の選択、辞書渡しへの変換、中間表現の生成 |
| `src/runtime.ml` | 中間表現と call-by-need 評価器 (変数は「何枠外側の何番目」で参照) |
| `src/prims.ml` | 組み込み関数 (`int.add` など、private API) |
| `src/prelude.rncl` | Bool / Maybe / Result / List / 演算子の定義 (Ranuncula で記述、ビルド時に埋め込み) |
| `src/printer.ml` | 最後の式の値を型にもとづいて表示 |
| `src/driver.ml` | 全体の流れと、スタック・GC の設定 |
| `bin/main.ml` | コマンドライン (`rncl`) |
| `tests/run_tests.ml` | `tests/cases/*.rncl` の先頭行 `;; expect:` / `;; error:` と照合 |

### 深い再帰について
遅延評価は深い再帰を使うため、`rncl` は起動時に `ulimit -s unlimited` を設定して自分自身を起動し直します。
また OCaml 4.14 はマイナー GC のたびにスタック全体を走査し、深い再帰で GC が二乗の時間になるため、マイナーヒープを 32M ワードに広げています。

## 実装の要点

### 直和型の型検査
`Maybe a` は名前付きの型として保持し、**関数型と単一化するときだけ** `-> r (-> a r) r` に1段展開します (r は展開ごとに新しい型変数)。

- `List` のような再帰的な型も無限に展開せずに済む
- 同じ値を異なる結果型で場合分けできる (展開のたびに r が新しくなるため)

### 型による実装の選択
- 注釈 `show : -> a Text` の直後に続く同じ名前の定義を順に検査し、注釈の型変数が具体化されたものを「実装」、されなかったものを普通の多相関数とする。
- 名前の出現ごとに制約を記録し、定義の終わりに「単一化できる実装がちょうど1つ」のものから確定させる。
- 型変数が残って選べない制約は、トップレベル定義の**辞書引数**に回す (仕様 7 章 規則 5)。`check` で `;; 必要な実装:` として表示される。
- 実装の中で別の実装が必要な場合 (`show : \ (List a)` の中の `show` at `a`) も同じ仕組みで扱う。解決の深さが 64 を超えたらエラーにする (規則 6 の代わり)。

### 値の表示
`Sum` にはコンストラクタ名がないため、トップレベルのラムダ定義を試しに呼び、各場合をそのまま作る定義 (`some`, `cons` など) を探して名前に使います。
`Fields` が「なし」と「要素 + 自分自身」の2つの直和型はリストとして `[1 2 3]` と表示します。負の数は `~5` と表示します。

## 仕様で「処理系が定める」とされた事項

| 項目 | この実装 |
|---|---|
| 値の表示の形式 | 上記「値の表示」のとおり |
| `Int` の溢れ (未規定) | 64bit の2の補数で折り返す |
| 実装の探索の深さの上限 | 64 |
| `int.div` の失敗の型 | `Result Int Text` (失敗時は `err "0 による除算"`) |

## 仕様 0.1.1 への対応

- 直和型を注釈した定義では、返り値の型 `r` を剛性型変数として検査する (仕様 6.3)。注釈の返り値の位置を辿るときだけ剛性にし、引数の位置の直和型は普通の型変数で展開する。
- `/` (Int) は `int.div` の `Result` を場合分けして、0 除算で `0` を返す。
- `=` に `Bool` の実装がある。
- 大文字の判定、注釈の及ぶ範囲、同じ型の注釈による実装の追加、`Float` の `mod`、`float.to-int`、`nan` / `inf` は仕様どおり。

## 仕様に残っている検討事項 (実装から見て)

- `mod` には `Result` を返す版が定められていない (`int.div` のみ)。
- `int.div` の失敗の型 (`e`) が定められていない。この実装は `Text` にした。

## 未対応のもの

- 型を値として使うこと (関数に `Int` を渡すなど)、型の並びの中の `%n` (依存型)。仕様でも未決定。
- 式の中 (ラムダの内側など) の束縛での型による実装の選択
- 実装どうしの相互再帰、多相再帰 (別の型での再帰呼び出し)
- `Array` の永続ベクタ (現在は配列のコピーで O(n) 更新)
- 深い再帰はシステムスタックを使う (`ulimit -s` を変更できない環境では深さに上限がある)

## 組み込み関数 (private API)

`int.add sub mul div mod pow neg eq lt gt le ge to-text to-float`,
`float.add sub mul div mod pow neg eq lt gt le ge to-text to-int nan inf`,
`text.concat length eq lt gt le ge`,
`array.empty push get set length`。
命名の形は仕様で決定済み、個別の一覧は仕様の未決定事項です。
