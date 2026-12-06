# 診断と実行時の失敗の番号

Rana が出す診断 (検査のエラーと警告) と実行時の失敗の一覧です (仕様 D65。文面は処理系が定める)。このファイルは `tools/gen_messages.py` が `src/msg/messages.tsv` から作ります。

- 番号の頭の文字は種類を表します。`E` は検査のエラー (字句、構文、型、名前、読み込み)、`W` は警告、`R` は実行時の失敗です。
- 番号は一度付けたら意味を変えません。使わなくなった番号は、別の意味に使い回しません。
- 文面は英語が標準です。環境変数 `RANA_LANG=ja` か、コマンドラインの `--lang ja` で日本語にします (`--lang` が優先)。ブラウザ版は `run`、`check`、`test` の引数の `lang` で選びます。
- `%s` や `%d` の部分には、名前、型、数などが入ります。

## E: 検査のエラー (終了コード 2)

| 番号 | 英語 | 日本語 | 分類 |
|---|---|---|---|
| E0101 | the invisible character U+%04X cannot be used in an identifier | 見えない文字 U+%04X は識別子に使えません | 字句 |
| E0102 | unterminated string literal | 文字列リテラルが閉じていません | 字句 |
| E0103 | invalid escape sequence (allowed:   \t \r \" \\ \u{XXXX}) | 不正なエスケープです (使えるのは   \t \r \" \\ \u{XXXX}) | 字句 |
| E0104 | the source is not valid UTF-8 (byte 0x%02X) | ソースが UTF-8 として正しくありません (0x%02X のバイト) | 字句 |
| E0105 | U+%04X cannot be used as whitespace (whitespace is only space, tab, line feed and carriage return) | U+%04X は空白として使えません (空白はスペース、タブ、改行、復帰の4つだけです) | 字句 |
| E0106 | number literal `%s`: the denominator of the fraction is 0 | 数値リテラル `%s`: 分数の分母が 0 です | 字句 |
| E0107 | implementation limit: the exponent of the number literal `%s` is too large (the exponent of a Num literal must be at most %d in absolute value) | 処理系の限界: 数値リテラル `%s` の指数が大きすぎます (Num の指数表記の指数は絶対値 %d まで) | 字句 |
| E0108 | malformed number literal `%s` | 数値リテラル `%s` の形式が正しくありません | 字句 |
| E0109 | `%s`: a token starting with `%` must have the form `%n` (a decimal number without a leading 0) | `%s`: `%` で始まるトークンは `%n` (0 で始まらない10進数) の形だけです | 字句 |
| E0201 | an expression that is not a binding appears to the left of `,` | `,` の左に束縛以外の式があります | 構文 |
| E0202 | the `(` of the %s has no matching `)` | %s の `(` に対応する `)` がありません | 構文 |
| E0203 | `)` expected | `)` が必要です | 構文 |
| E0204 | write the sugar name and `(` right after `#` without spaces (e.g. `#list(1 2)`) | `#` の直後に、空白を置かずに構文糖の名前と `(` を書いてください (例: `#list(1 2)`) | 構文 |
| E0205 | the `\` has no matching `,` | `\` に対応する `,` がありません | 構文 |
| E0206 | no argument types after `\` | `\` の後ろに引数の型が1つもありません | 構文 |
| E0207 | `_` is a reserved symbol and cannot be the name of a definition | `_` は予約された記号なので、定義の名前にできません | 構文 |
| E0208 | `%s` is a positional reference and cannot be the name of a definition | `%s` は位置による参照なので、定義の名前にできません | 構文 |
| E0209 | the binding `%s :` has no matching `,` | 束縛 `%s :` に対応する `,` がありません | 構文 |
| E0210 | `,` expected after `#derive( ... )` | `#derive( ... )` の後ろに `,` が必要です | 構文 |
| E0211 | `#ns` can only appear at the top of a source or directly inside another `#ns` | `#ns` はソースの直下か、別の `#ns` の直下にだけ置けます | 構文 |
| E0212 | `#deprecated` can only appear directly inside a namespace | `#deprecated` は名前空間の直下にだけ置けます | 構文 |
| E0213 | `#extern` can only appear directly inside a namespace | `#extern` は名前空間の直下にだけ置けます | 構文 |
| E0214 | `#project` can only appear at the top of a source | `#project` はソースの直下にだけ置けます | 構文 |
| E0215 | `,` expected after `#as( ... )` | `#as( ... )` の後ろに `,` が必要です | 構文 |
| E0216 | the destructuring binding `( ... ) :` has no matching `,` | 束縛での分解 `( ... ) :` に対応する `,` がありません | 構文 |
| E0217 | `,` expected after `#sum( ... )` | `#sum( ... )` の後ろに `,` が必要です | 構文 |
| E0218 | the inside of `#sum` must start with `TypeName : ...` | `#sum` の括弧の中は `型の名前 : ...` で始めてください | 構文 |
| E0219 | `:` expected after the type name in `#sum` | `#sum` の型の名前の後ろに `:` が必要です | 構文 |
| E0220 | the `(` of `#sum` has no matching `)` | `#sum` の `(` に対応する `)` がありません | 構文 |
| E0221 | write a constructor as `(name Type...)` | コンストラクタは `(名前 型...)` の形で書いてください | 構文 |
| E0222 | constructor name expected | コンストラクタの名前が必要です | 構文 |
| E0223 | the `(` of the constructor has no matching `)` | コンストラクタの `(` に対応する `)` がありません | 構文 |
| E0224 | the `(` of `#derive` has no matching `)` | `#derive` の `(` に対応する `)` がありません | 構文 |
| E0225 | inside `#derive`, list a type name followed by names with implementations | `#derive` の括弧の中は、型の名前と実装を持つ名前を並べてください | 構文 |
| E0226 | `#derive` needs a type name | `#derive` には型の名前が必要です | 構文 |
| E0227 | the inside of `#ns` must start with the namespace name | `#ns` の括弧の中は名前空間の名前で始めてください | 構文 |
| E0228 | write `#deprecated` as `#deprecated(name "description")` | `#deprecated` は `#deprecated(名前 "説明")` の形で書いてください | 構文 |
| E0229 | write `#extern` as `#extern(name (Type) "module file" "function name")` | `#extern` は `#extern(名前 (型) "モジュールのファイル" "関数名")` の形で書いてください | 構文 |
| E0230 | a source written as a bare sequence of bindings cannot contain `#ns` or `#project` (bare bindings and `#ns` / `#project` cannot be mixed in one source) | 束縛の並びだけで書いたソースに `#ns` や `#project` は置けません (束縛の並びと `#ns`、`#project` を同じソースに混ぜることはできません) | 構文 |
| E0231 | a destructuring binding cannot appear directly inside a namespace (define each name with an accessor function instead) | 束縛での分解は名前空間の直下には置けません (取り出す関数で1つずつ定義してください) | 構文 |
| E0232 | a `\` binding cannot appear directly inside a namespace | 名前空間の直下には `\` による束縛を置けません | 構文 |
| E0233 | no binding after `,` inside the namespace | 名前空間の中で、`,` の後ろに束縛がありません | 構文 |
| E0234 | no binding after `,` | `,` の後ろに束縛がありません | 構文 |
| E0235 | the `(` of `#ns` has no matching `)` | `#ns` の `(` に対応する `)` がありません | 構文 |
| E0236 | a namespace can only contain definitions, type annotations, type definitions, `#sum`, `#derive`, `#as`, `#deprecated`, `#extern` and `#ns` (no trailing expression) | 名前空間の中には、定義、型注釈、型の定義、`#sum`、`#derive`、`#as`、`#deprecated`、`#extern`、`#ns` だけを置けます (最後に式は置けません) | 構文 |
| E0237 | `,` or the end of the source expected after a binding | 束縛の後ろには `,` か、ソースの終わりが必要です | 構文 |
| E0238 | `,` or `)` expected after a binding inside a namespace | 名前空間の中の束縛の後ろには `,` か `)` が必要です | 構文 |
| E0239 | write `#as` as `#as(namespace alias)` | `#as` は `#as(名前空間 別名)` の形で書いてください | 構文 |
| E0240 | the `(` has no matching `)` | `(` に対応する `)` がありません | 構文 |
| E0241 | empty parentheses cannot be used as a pattern | 空の括弧はパターンに書けません | 構文 |
| E0242 | the `(` of `#case` has no matching `)` | `#case` の `(` に対応する `)` がありません | 構文 |
| E0243 | write a `#case` arm as `(pattern , body)` | `#case` のアームは `(パターン , 本体)` の形で書いてください | 構文 |
| E0244 | write a `#case` arm as `(pattern , body)` (the `,` is missing) | `#case` のアームは `(パターン , 本体)` の形で書いてください (`,` がありません) | 構文 |
| E0245 | `)` expected at the end of the `#case` arm | `#case` のアームの `)` が必要です | 構文 |
| E0246 | `#case` needs at least one arm | `#case` にはアームが1つ以上必要です | 構文 |
| E0247 | a binding `name :` cannot appear in the middle of a function application | 関数適用の途中に束縛 `名前 :` は置けません | 構文 |
| E0248 | `#%s` can only appear where a binding is expected | `#%s` は束縛の位置にだけ置けます | 構文 |
| E0249 | the `(` of the sugar has no matching `)` | 構文糖の `(` に対応する `)` がありません | 構文 |
| E0250 | unexpected end of expression | 式が途中で終わっています | 構文 |
| E0251 | `%s` is not allowed here (an expression is expected) | ここに `%s` は置けません (式が必要です) | 構文 |
| E0252 | unexpected token `%s` | 予期しないトークン `%s` です | 構文 |
| E0253 | a `#project` value must be a string or a `#list` of strings | `#project` の値には文字列か、文字列の `#list` だけを書けます | 構文 |
| E0254 | write the inside of `#project` as a sequence of `(item value)` | `#project` の中は `(項目の名前 値)` の並びで書いてください | 構文 |
| E0255 | the `#project` item has no name | `#project` の項目の名前がありません | 構文 |
| E0256 | `#project` has no item `%s` (allowed: spec sources entry) | `#project` に項目 `%s` はありません (使えるのは spec sources entry) | 構文 |
| E0257 | the `#project` item `%s` is duplicated | `#project` の項目 `%s` が重複しています | 構文 |
| E0258 | write a `#project` item as `(item value)` | `#project` の項目は `(項目の名前 値)` の形で書いてください | 構文 |
| E0259 | only `#ns( ... )` and `#project( ... )` can appear at the top of a source%s | ソースの直下には `#ns( ... )` と `#project( ... )` だけを置けます%s | 構文 |
| E0260 | `,` or the end of the source expected after `#ns( ... )` | `#ns( ... )` の後ろには `,` か、ソースの終わりが必要です | 構文 |
| E0261 | a source needs at least one `#ns( ... )` or `#project( ... )` | ソースには `#ns( ... )` か `#project( ... )` が1つ以上必要です | 構文 |
| E0301 | invalid namespace name in `#as` | `#as` の名前空間の名前が正しくありません | 構文糖 |
| E0302 | the target of `#as`, `%s`, is not a namespace (write the full name from the root) | `#as` の対象 `%s` は名前空間ではありません (root からの完全な名前で書いてください) | 構文糖 |
| E0303 | the alias `%s` must start with a lowercase ASCII letter and must not contain `.` | 別名 `%s` は、ASCII の小文字の英字で始め、`.` を含まない名前にしてください | 構文糖 |
| E0304 | the key %s appears twice in `#map` (literal keys with the same value are not allowed) | `#map` のキー %s が2回あります (同じ値のリテラルのキーは書けません) | 構文糖 |
| E0305 | each `#map` entry must contain exactly two atoms, a key and a value | `#map` の要素の括弧の中は、キーと値の2つの atom にしてください | 構文糖 |
| E0306 | write each `#map` entry as two atoms in parentheses, like `(key value)` | `#map` の要素は `(キー 値)` のように、2つの atom を括弧で囲んで書いてください | 構文糖 |
| E0307 | the element %s appears twice in `#set` (literal elements with the same value are not allowed) | `#set` の要素 %s が2回あります (同じ値のリテラルの要素は書けません) | 構文糖 |
| E0308 | the `}` in `#fmt` has no matching `{` (write a literal `}` as `}}`) | `#fmt` の `}` に対応する `{` がありません (文字の `}` は `}}` と書きます) | 構文糖 |
| E0309 | unclosed `{` in `#fmt` | `#fmt` の `{` が閉じていません | 構文糖 |
| E0310 | `{ }` in `#fmt` can contain only a single name (no function application or spaces) | `#fmt` の `{ }` の中には名前を1つだけ書けます (関数の適用や空白は書けません) | 構文糖 |
| E0311 | no name inside `{ }` in `#fmt` | `#fmt` の `{ }` の中に名前がありません | 構文糖 |
| E0312 | no name after `{` in `#fmt` | `#fmt` の `{` の後ろに名前がありません | 構文糖 |
| E0313 | a literal cannot appear inside `{ }` in `#fmt` (write a name) | `#fmt` の `{ }` の中にリテラルは書けません (名前を書いてください) | 構文糖 |
| E0314 | `_` cannot appear inside `{ }` in `#fmt` (write a name) | `#fmt` の `{ }` の中に `_` は書けません (名前を書いてください) | 構文糖 |
| E0315 | a type name cannot appear inside `{ }` in `#fmt` (write a value name) | `#fmt` の `{ }` の中に型の名前は書けません (値の名前を書いてください) | 構文糖 |
| E0316 | `#fmt` takes exactly one string literal | `#fmt` の括弧の中は文字列リテラル1つにしてください | 構文糖 |
| E0317 | `#sum` can only appear directly inside a namespace | `#sum` は名前空間の直下にだけ置けます | 構文糖 |
| E0318 | `#derive` can only appear directly inside a namespace | `#derive` は名前空間の直下にだけ置けます | 構文糖 |
| E0319 | an unnamed `#( ... )` cannot be used here (it is only for named arguments after `\`) | 名前のない `#( ... )` はここでは使えません (`\` の後ろの名前付きの引数でのみ使えます) | 構文糖 |
| E0320 | `#%s` needs an initial value | `#%s` には初期値が必要です | 構文糖 |
| E0321 | `#then` needs a first value | `#then` には最初の値が必要です | 構文糖 |
| E0322 | `#io` needs a first value | `#io` には最初の値が必要です | 構文糖 |
| E0323 | invalid regular expression (invalid-regex): %s | 正しくない正規表現です (invalid-regex): %s | 構文糖 |
| E0324 | `#re` takes exactly one string literal | `#re` の括弧の中は文字列リテラル1つにしてください | 構文糖 |
| E0325 | the `#bytes` element %s is not an integer from 0 to 255 | `#bytes` の要素 %s は 0 以上 255 以下の整数ではありません | 構文糖 |
| E0326 | `#bytes` elements must be integer literals from 0 to 255 | `#bytes` の要素は 0 以上 255 以下の整数のリテラルにしてください | 構文糖 |
| E0327 | there is no sugar `#%s` (available: #list #array #map #set #bytes #pipe #pipef #then #io #re #fmt #case #new #copy) | 構文糖 `#%s` はありません (使えるのは #list #array #map #set #bytes #pipe #pipef #then #io #re #fmt #case #new #copy) | 構文糖 |
| E0328 | the named argument `%s` must not contain `.` | 名前付きの引数の名前 `%s` に `.` は使えません | 構文糖 |
| E0329 | the named argument `%s` has no type (write `#(%s _)` to let it be inferred) | 名前付きの引数 `%s` に型がありません (推論に任せる場合は `#(%s _)`) | 構文糖 |
| E0330 | the named argument `%s` must start with a lowercase ASCII letter | 名前付きの引数の名前 `%s` は、ASCII の小文字の英字で始めてください | 構文糖 |
| E0331 | write a named argument as `#(name Type)` | 名前付きの引数は `#(名前 型)` の形で書いてください | 構文糖 |
| E0332 | the named field `%s` has no type | 名前付きのフィールド `%s` に型がありません | 構文糖 |
| E0333 | the field name `%s` must not contain `.` | フィールドの名前 `%s` に `.` は使えません | 構文糖 |
| E0334 | duplicate field name `%s` | フィールドの名前 `%s` が重複しています | 構文糖 |
| E0335 | named and unnamed fields cannot be mixed in the constructor `%s` | コンストラクタ `%s` の中で、名前付きのフィールドと名前のないフィールドを混ぜられません | 構文糖 |
| E0336 | the type name in `#sum` must start with an uppercase letter | `#sum` の型の名前は大文字で始めてください | 構文糖 |
| E0337 | `#sum` needs at least one constructor | `#sum` にはコンストラクタが1つ以上必要です | 構文糖 |
| E0338 | the constructor name `%s` must start with a lowercase ASCII letter | コンストラクタの名前 `%s` は、ASCII の小文字の英字で始めてください | 構文糖 |
| E0339 | the constructor name `%s` must not contain `.` | コンストラクタの名前 `%s` に `.` は使えません | 構文糖 |
| E0340 | duplicate constructor name `%s` | コンストラクタの名前 `%s` が重複しています | 構文糖 |
| E0341 | the type `%s` in `#derive` is not defined with `#sum` | `#derive` の型 `%s` は、`#sum` で定義した型ではありません | 構文糖 |
| E0342 | the type `%s` has a field of function type, so `%s` cannot be derived for it | フィールドに関数型を含む型 `%s` には `%s` を作れません | 構文糖 |
| E0343 | `#derive` can only create `=`, `show`, `display` and `<` (not `%s`) | `#derive` で作れるのは `=`、`show`、`display`、`<` だけです (`%s` は作れません) | 構文糖 |
| E0344 | the alias `%s` is defined twice in the same namespace | 同じ名前空間の中に別名 `%s` が2つあります | 構文糖 |
| E0345 | the namespace name `%s` must start with a lowercase ASCII letter and must not contain `.` | 名前空間の名前 `%s` は、ASCII の小文字の英字で始め、`.` を含まない名前にしてください | 構文糖 |
| E0401 | `%s`: `%` must be followed by a decimal number without a leading 0 | `%s`: `%` の後ろは 0 で始まらない10進数で書いてください | 型 |
| E0402 | %s: `%s` and `%s` do not match | %s: `%s` と `%s` が一致しません | 型 |
| E0403 | %s: where `%s` is expected, a value of type `%s` cannot be used%s | %s: `%s` の位置に `%s` の値は置けません%s | 型 |
| E0404 | %s: the annotation `%s` and the definition `%s` do not match%s | %s: 注釈 `%s` と定義 `%s` が一致しません%s | 型 |
| E0405 | the alias `%s` contains itself; define recursive types with `Sum` | 別名 `%s` が自分自身を含んでいます。再帰する型は `Sum` で定義してください | 型 |
| E0406 | the type `%s` is not defined | 型 `%s` は定義されていません | 型 |
| E0407 | the type `%s` takes %d arguments (%d given) | 型 `%s` には引数が %d 個必要です (%d 個あります) | 型 |
| E0408 | `%n` in a type list is not supported during 0.x (it can only be used inside a type definition) | 型の並びの中の `%n` は 0.x の間は扱いません (型の定義の中でのみ使えます) | 型 |
| E0409 | there is no argument for `%s` | `%s` に対応する引数がありません | 型 |
| E0410 | `%s` can only be used on the right-hand side of a type definition | `%s` は型の定義の右辺でのみ使えます | 型 |
| E0411 | `->` needs argument types and a return type | `->` には引数の型と返り値の型が必要です | 型 |
| E0412 | the type variable `%s` cannot be used here | ここでは型変数 `%s` は使えません | 型 |
| E0413 | invalid type expression | 型の式として正しくありません | 型 |
| E0414 | `%n` in a type list is not supported during 0.x | 型の並びの中の `%n` は 0.x の間は扱いません | 型 |
| E0415 | `%s` is a core type of the language and cannot be defined | 言語の核の型の名前 `%s` は定義できません | 型 |
| E0416 | only `Type` is supported as a parameter of a type definition | 型の定義の引数は `Type` のみ対応しています | 型 |
| E0417 | `Sum` needs at least one `(Fields ...)` | `Sum` には `(Fields ...)` が1つ以上必要です | 型 |
| E0418 | write the arguments of `Sum` as `(Fields ...)` | `Sum` の引数は `(Fields ...)` で書いてください | 型 |
| E0419 | the type `%s` is defined twice in the same namespace | 型 `%s` が同じ名前空間で2回定義されています | 型 |
| E0420 | applying arguments to a value that is not a function (type `%s`) | 関数ではない値 (型 `%s`) に引数を適用しています | 型 |
| E0431 | `#extern`: the type is nested too deeply | `#extern`: 型の入れ子が深すぎます | #extern |
| E0432 | `#extern`: only Num, Bytes, Float, Text and types defined with #sum can be passed (`%s` cannot) | `#extern`: 受け渡せるのは Num、Bytes、Float、Text と #sum で定義した型の値だけです (`%s` は使えません) | #extern |
| E0433 | `#extern`: the type must be concrete (no type variables) | `#extern`: 型は具体的な型にしてください (型変数を含む型は使えません) | #extern |
| E0434 | `#extern`: the type must be a function type or a non-function `Io a` | `#extern`: 型は関数型か、関数でない `Io a` の型にしてください | #extern |
| E0435 | `#extern`: the module `%s` imports `%s.%s`, which cannot be provided (only WASI 0.1 imports are provided) | `#extern`: モジュール `%s` の import `%s.%s` は用意できません (用意できるのは WASI 0.1 の import) | #extern |
| E0436 | `#extern`: the module `%s` has imports, so `%s` must be declared with an Io return type | `#extern`: モジュール `%s` は import を持つので、`%s` は返り値が Io の型で宣言してください | #extern |
| E0437 | `#extern`: the module `%s` does not export the function `%s` | `#extern`: モジュール `%s` は関数 `%s` を公開していません | #extern |
| E0441 | `_` is a reserved symbol and cannot be used as a value | `_` は予約された記号なので、値として使えません | 名前 |
| E0442 | there is no argument for `%s` (there are %d arguments) | `%s` に対応する引数がありません (引数は %d 個) | 名前 |
| E0443 | `%s` cannot be used outside a lambda | `%s` はラムダの外では使えません | 名前 |
| E0444 | using the type name `%s` as a value is not supported during 0.x | 型の名前 `%s` を値として使うことは 0.x の間は扱いません | 名前 |
| E0445 | `%s` is a private name (it starts with `_`) and cannot be referenced from outside the namespace `%s` | `%s` は外に見せない名前 (`_` で始まる名前) なので、名前空間 `%s` の外からは参照できません | 名前 |
| E0446 | there is no accessor `%s` (it is not created because the field is not shared by all constructors; use `#case`) | 取り出す関数 `%s` はありません (すべてのコンストラクタに共通するフィールドではないので作られません。`#case` を使ってください) | 名前 |
| E0447 | the name `%s` is not defined | 名前 `%s` は定義されていません | 名前 |
| E0448 | the type annotation `%s` is not immediately followed by a definition of the same name | 型注釈 `%s` の直後に同じ名前の定義がありません | 名前 |
| E0449 | the binding name `%s` must not contain `.` | 束縛の名前 `%s` に `.` は使えません | 名前 |
| E0450 | the definition name `%s` must not contain `.` (`.` only separates namespaces in full names) | 定義の名前 `%s` に `.` は使えません (`.` は完全な名前で名前空間を区切るときだけに使います) | 名前 |
| E0451 | the type annotation `%s` is not immediately followed by a definition of `%s` (the next binding is `%s`) | 型注釈 `%s` の直後に `%s` の定義がありません (次の束縛は `%s` です) | 名前 |
| E0452 | `%s` is defined twice | `%s` が2回定義されています | 名前 |
| E0453 | in the namespace `%s`, `%s` is defined twice | 名前空間 `%s` の中で `%s` が2回定義されています | 名前 |
| E0454 | there are two namespaces named `%s` | 同じ名前の名前空間 `%s` が2つあります | 名前 |
| E0455 | `#deprecated`: the namespace `%s` has no `%s` directly inside it | `#deprecated`: 名前空間 `%s` の直下に `%s` がありません | 名前 |
| E0456 | `#deprecated`: `%s` is marked `#deprecated` twice | `#deprecated`: `%s` に `#deprecated` が2回置かれています | 名前 |
| E0457 | the entry point `main.main` (`main` in the namespace `main`) is missing | エントリポイント `main.main` (名前空間 `main` の中の `main`) がありません | 名前 |
| E0458 | the entry point `%s` is missing | エントリポイント `%s` がありません | 名前 |
| E0459 | type variables remain in the entry point `%s`, so implementations cannot be selected (required: %s) | エントリポイント `%s` で型変数が残り、実装を選べません (必要な実装: %s) | 名前 |
| E0461 | inside an implementation of `%s`, it cannot call itself at a different type (polymorphic recursion; see the spec section on polymorphic recursion) | `%s` の実装の中で、自分自身を別の型で呼ぶこと (多相再帰) はできません (仕様「多相再帰」) | 実装 |
| E0462 | resolving the implementation of `%s` does not terminate (the type required by the implementation is not smaller than the original type) | `%s` の実装の解決が終わりません (実装が必要とする型が元の型より小さくなっていません) | 実装 |
| E0463 | no implementation of `%s` matches the type `%s` (it matches none of the implementation types) | `%s` の型 `%s` に合う実装がありません (どの実装の型とも一致しません) | 実装 |
| E0464 | `%s`: type variables remain in the type `%s`, so no implementation can be selected | `%s` の型 `%s` に型変数が残っており、実装を選べません | 実装 |
| E0465 | `%s`: the type `%s` is not an instance of any implementation type, so no implementation can be selected | `%s` の型 `%s` は、どの実装の型を具体化した形にもなっていないので、実装を選べません | 実装 |
| E0466 | `%s` has no implementation for the type `%s` | `%s` の型 `%s` に対する実装がありません | 実装 |
| E0467 | `%s`: the type `%s` matches %d implementations, and one cannot be chosen | `%s` の型 `%s` に合う実装が %d 個あり、1つに選べません | 実装 |
| E0468 | `%s`: the type `%s` is ambiguous, so no implementation can be selected | `%s` の型 `%s` が決まらず、実装を選べません | 実装 |
| E0469 | `%s` has two implementations for the type `%s` (see the spec section on coherence) | `%s` の型 `%s` の実装が2つあります (仕様「一貫性」) | 実装 |
| E0470 | `%s`: the implementation `%s` overlaps with the implementation `%s` (see the spec section on coherence) | `%s` の実装 `%s` は、実装 `%s` と重なり合っています (仕様「一貫性」) | 実装 |
| E0471 | the declaration of a name with implementations needs type variables | 実装を持つ名前の宣言には型変数が必要です | 実装 |
| E0472 | `%s` is already declared | `%s` は宣言済みです | 実装 |
| E0473 | the prelude definition of `%s` is not an implementation | プレリュードの `%s` の定義が実装になりません | 実装 |
| E0474 | only some of the definitions of `%s` are implementations | `%s` の定義の一部だけが実装になります | 実装 |
| E0475 | the declaration of `%s`, a name with implementations, needs type variables (a type annotation not followed by a definition is a declaration) | 実装を持つ名前 `%s` の宣言には型変数が必要です (定義の続かない型注釈は宣言になります) | 実装 |
| E0476 | `%s`, a name with implementations, is already declared with the same type | 実装を持つ名前 `%s` は、同じ型ですでに宣言されています | 実装 |
| E0477 | `%s` is not a name with implementations | `%s` は実装を持つ名前ではありません | 実装 |
| E0478 | the definition created by `#derive` is not an implementation of `%s` | `#derive` の定義が `%s` の実装になりません | 実装 |
| E0479 | in the namespace `%s`, `%s` is defined twice (`%s` is declared, and this definition is not an implementation) | 名前空間 `%s` の中で `%s` が2回定義されています (`%s` の宣言があり、この定義は実装になりません) | 実装 |
| E0480 | only some of the definitions after the annotation of `%s` are implementations (either all or none of them must be implementations) | `%s` の注釈に続く定義の一部だけが実装になります (すべて実装になるか、どれも実装にならないかのどちらかにしてください) | 実装 |
| E0481 | the constructor `%s` has %d fields (the pattern has %d) | コンストラクタ `%s` のフィールドは %d 個です (パターンには %d 個あります) | パターン |
| E0482 | `%s` in the pattern is a constructor name hidden by a local binding, so it cannot be used as a variable either | パターンの `%s` は、式の中の束縛で隠されたコンストラクタの名前なので、変数としても使えません | パターン |
| E0483 | `%s` in the pattern is not a constructor | パターンの `%s` はコンストラクタではありません | パターン |
| E0484 | invalid pattern (allowed: `_`, variables, literals, `(constructor pattern...)`) | パターンとして正しくありません (`_`、変数、リテラル、`(コンストラクタ パターン...)` が書けます) | パターン |
| E0485 | `(%s)`: `%s` is a constructor name, so the short form cannot be used; write `(%s other-name)` | `(%s)`: `%s` はコンストラクタの名前なので省略形は使えません。`(%s 別の名前)` と書いてください | パターン |
| E0486 | write only one pattern for the field `%s` | フィールド `%s` のパターンは1つだけ書いてください | パターン |
| E0487 | the constructor `%s` has no field `%s` | コンストラクタ `%s` にフィールド `%s` はありません | パターン |
| E0488 | named and positional fields cannot be mixed in a pattern for the constructor `%s` | コンストラクタ `%s` のパターンで、名前で書いたフィールドと位置で書いたフィールドを混ぜられません | パターン |
| E0489 | the field `%s` appears twice in the pattern | パターンでフィールド `%s` を2回書いています | パターン |
| E0490 | `%s` in the pattern is hidden by a local binding, so it cannot be used as a constructor | パターンの `%s` は、式の中の束縛で隠されているので、コンストラクタとして使えません | パターン |
| E0491 | `%s` in the pattern is not a constructor defined with `#sum` | パターンの `%s` は `#sum` で定義したコンストラクタではありません | パターン |
| E0492 | a top-level pattern cannot be just the variable `%s` (this guards against misspelled constructor names; refer to the value itself by the name of the scrutinee) | 最上位のパターンに変数 `%s` だけを書くことはできません (コンストラクタの名前の打ち間違いを防ぐため。値そのものは場合分けする値の名前で使ってください) | パターン |
| E0493 | invalid pattern | パターンとして正しくありません | パターン |
| E0494 | the variable `%s` is used twice in one arm | 1つのアームの中で、変数 `%s` を2回使っています | パターン |
| E0495 | constructors of different types, `%s` and `%s`, appear in the same position | 同じ位置に、違う型のコンストラクタ `%s` と `%s` があります | パターン |
| E0496 | constructors and literals are mixed in the same position | 同じ位置に、コンストラクタとリテラルが混ざっています | パターン |
| E0497 | `#case` does not handle the case `%s` | `#case` で `%s` の場合がありません | パターン |
| E0498 | `#case` does not handle all cases | `#case` で漏れている場合があります | パターン |
| E0499 | write the left side of a destructuring binding as `(constructor pattern...)` | 束縛での分解の左側は `(コンストラクタ パターン...)` の形で書いてください | パターン |
| E0500 | a destructuring pattern cannot contain literals (use `#case` when the value might not match) | 束縛での分解のパターンには、リテラルは書けません (合わないかもしれない場合は `#case` を使ってください) | パターン |
| E0501 | the type of the constructor `%s` in the destructuring pattern has %d constructors (only irrefutable patterns are allowed; use `#case`) | 束縛での分解のパターンのコンストラクタ `%s` の型にはコンストラクタが %d 個あります (必ず合うパターンだけが書けます。`#case` を使ってください) | パターン |
| E0511 | write the fields of `#%s` as `(field expression)` | `#%s` のフィールドは `(フィールドの名前 式)` の形で書いてください | #new と #copy |
| E0512 | `#%s` can only be used with constructors that have named fields (the fields of `%s` have no names) | `#%s` は名前付きのフィールドを持つコンストラクタにだけ使えます (`%s` のフィールドには名前がありません) | #new と #copy |
| E0513 | `#%s`: `%s` is not a constructor defined with `#sum` | `#%s` の `%s` は `#sum` で定義したコンストラクタではありません | #new と #copy |
| E0514 | `#%s` must start with a constructor name | `#%s` の最初は、コンストラクタの名前です | #new と #copy |
| E0515 | `#%s`: the field `%s` is given twice | `#%s` でフィールド `%s` を2回指定しています | #new と #copy |
| E0516 | `#new` needs a constructor name | `#new` にはコンストラクタの名前が必要です | #new と #copy |
| E0517 | `#new`: the constructor `%s` is missing the field `%s` | `#new` でコンストラクタ `%s` のフィールド `%s` がありません | #new と #copy |
| E0518 | the field `%s` is not shared by all constructors of the type (there is no accessor `%s.%s`), so `#copy` cannot change it | フィールド `%s` は型のすべてのコンストラクタに共通しないので (取り出す関数 `%s.%s` がないので)、`#copy` で変えられません | #new と #copy |
| E0519 | write `#copy` as `#copy(constructor value (field expression)...)` | `#copy` は `#copy(コンストラクタ 値 (フィールド 式)...)` の形で書いてください | #new と #copy |
| E0601 | implementation limit: the expression is nested too deeply to check (split deeply nested parentheses, long #pipe / #pipef / #then / #io chains, or #case with many arms) | 処理系の限界: 式の入れ子が深すぎて検査できません (括弧の入れ子、長い #pipe・#pipef・#then・#io、アームの多い #case を分けてください) | プロジェクトと読み込み |
| E0602 | there are two `#project`s (write it in only one of proj.rncl or main.rncl) | `#project` が2つあります (proj.rncl か main.rncl のどちらか1つに書いてください) | プロジェクトと読み込み |
| E0603 | both proj.rncl and main.rncl contain `#project` | proj.rncl と main.rncl の両方に `#project` があります | プロジェクトと読み込み |
| E0604 | `#project` sources: the folder `%s` does not exist | `#project` の sources: フォルダ `%s` がありません | プロジェクトと読み込み |
| E0605 | `#project` sources: `%s` does not exist | `#project` の sources: `%s` がありません | プロジェクトと読み込み |
| E0606 | `#project` sources: `%s` is not a .rncl file | `#project` の sources: `%s` は .rncl のファイルではありません | プロジェクトと読み込み |
| E0607 | the source contains an unpaired surrogate (U+%04X) | ソースに対になっていないサロゲート (U+%04X) があります | プロジェクトと読み込み |
| E0701 | the module `%s` uses ABI version %d (ranuncula_abi_version); Rana supports %d | モジュール `%s` の受け渡しの形の版 (ranuncula_abi_version) は %d です (Rana が扱えるのは %d) | 拡張のモジュール |
| E0702 | the module `%s` does not export ranuncula_abi_version : () -> i32, which returns its ABI version | モジュール `%s` は受け渡しの形の版を返す関数 ranuncula_abi_version : () -> i32 を公開していません | 拡張のモジュール |
| E0703 | cannot call ranuncula_abi_version of the module `%s`: %s | モジュール `%s` の ranuncula_abi_version を呼べません: %s | 拡張のモジュール |
| E0704 | cannot read the module file `%s` | モジュールのファイル `%s` が読めません | 拡張のモジュール |
| E0705 | cannot load the module file `%s` as wasm: %s | モジュールのファイル `%s` を wasm として読み込めません: %s | 拡張のモジュール |
| E0801 | unknown option: %s | 知らない指定です: %s | コマンドライン |
| E0802 | invalid value for --max-memory: %s | --max-memory の値が正しくありません: %s | コマンドライン |
| E0803 | cannot read the file: %s | ファイルを読めません: %s | コマンドライン |
| E0804 | no .rncl files to load | 読み込む .rncl ファイルがありません | コマンドライン |
| E0805 | the value of --lang must be en or ja: %s | --lang の値は en か ja です: %s | コマンドライン |
| E0999 | internal error (checking): %s | 内部エラー (検査): %s | 内部エラー |

## W: 警告

| 番号 | 英語 | 日本語 | 分類 |
|---|---|---|---|
| W0001 | %s is deprecated. %s | %s は非推奨です。%s | 警告 |
| W0002 | the new binding of `%s` hides `%s`, a name with implementations (the implementations of the original name are unchanged) | `%s` の新しい束縛が、実装を持つ名前 `%s` を隠します (元の名前の実装の集まりは変わりません) | 警告 |
| W0003 | the type `%s` hides the type `%s` of the initial environment (the name refers to this definition) | 型 `%s` は初期環境の型 `%s` を隠します (この名前はこの定義を指します) | 警告 |
| W0004 | the name `%s` hides the name `%s` of the initial environment (the name refers to this definition) | 名前 `%s` は初期環境の名前 `%s` を隠します (この名前はこの定義を指します) | 警告 |
| W0005 | the namespace `%s` hides the namespace `%s` of the initial environment (`%s.x` refers to names in this namespace) | 名前空間 `%s` は、初期環境の名前空間 `%s` を隠します (`%s.x` はこの名前空間の名前を指します) | 警告 |
| W0006 | the alias `%s` hides the namespace with the same name (`%s.x` refers to names through the alias) | 別名 `%s` は、同じ名前の名前空間を隠します (`%s.x` は別名を通した名前になります) | 警告 |
| W0007 | the exponent %s of `^` is not an integer (it is truncated to %s; use math.pow for approximate powers) | `^` の指数 %s は整数ではありません (切り捨てて %s として扱います。近似の累乗には math.pow を使います) | 警告 |
| W0008 | this arm is unreachable (an earlier arm always matches first) | このアームには届きません (それより前のアームに先に合います) | 警告 |
| W0009 | write `#derive` in the namespace that defines the type `%s` (here it becomes an orphan implementation and is not selected automatically) | `#derive` の実装は、型 `%s` を定義した名前空間に書いてください (ここでは孤児の実装になり、自動では選ばれません) | 警告 |
| W0010 | the `#project` spec "%s" differs from the spec version %s that Rana implements%s | `#project` の spec "%s" は、Rana が対象とする仕様の版 %s と違います%s | 警告 |
| W0011 | the `#project` in this source is ignored (write `#project` in proj.rncl or main.rncl) | このソースの `#project` は無視します (`#project` は proj.rncl か main.rncl に書きます) | 警告 |
| W0012 | the `#project` in the source is ignored (in single-source mode only that source is read) | 単独のソースのモードのソースの `#project` は無視します (このモードでは、そのソースだけを読みます) | 警告 |

## R: 実行時の失敗 (終了コード 3)

| 番号 | 英語 | 日本語 | 分類 |
|---|---|---|---|
| R0001 | out of memory | メモリが足りません | 実行時の失敗 |
| R0002 | out of memory (the value to display is nested too deeply) | メモリが足りません (表示の入れ子が深すぎます) | 実行時の失敗 |
| R0003 | out of memory (%s) | メモリが足りません (%s) | 実行時の失敗 |
| R0004 | the value requires its own result to be computed (infinite loop) | 値の計算が自分自身の結果を必要としています (無限ループ) | 実行時の失敗 |
| R0005 | tried to apply arguments to a value that is not a function | 関数ではない値に引数を適用しようとしました | 実行時の失敗 |
| R0006 | a sum type value did not call any arm | 直和型の値がアームを呼びませんでした | 実行時の失敗 |
| R0007 | the bytes returned by the wasm function %s do not match the declared type | wasm の関数 %s が返したバイト列が、宣言の型に合いません | 実行時の失敗 |
| R0008 | the wasm function %s trapped: %s | wasm の関数 %s の実行が止まりました (trap): %s | 実行時の失敗 |
| R0999 | internal error: %s | 内部エラー: %s | 内部エラー |

## 番号のない部分の文面

説明に添える補足や、表示に使う語です。番号は付けず、日本語の文面で引きます。

| 英語 | 日本語 |
|---|---|
| the browser version cannot use modules with imports such as WASI (import: %s.%s) | ブラウザ版では import を持つモジュール (WASI など) は使えません (import: %s.%s) |
|  (a function value becomes a sum type value only when checked against a sum type annotation) |  (関数型の値は、直和型の型注釈と照らし合わせた場合にだけ直和型の値になります) |
|  (sum types and function types are different; a sum type value can be matched only at the head of a function application) |  (直和型と関数型は別の型です。直和型の値を場合分けできるのは、関数適用の先頭に置いた場合だけです) |
|  (a sum type value definition must return the result type r of the arm call as is) |  (直和型の値の定義では、アームを呼んだ結果の型 r をそのまま返す必要があります) |
| the result type of the function application does not match | 関数適用の結果の型が合いません |
| the argument type does not match | 引数の型が合いません |
| not a function | 関数ではありません |
| the type of the definition of `%s` does not match its annotation | `%s` の定義の型が注釈と一致しません |
| the types of the recursive uses of `%s` do not match | `%s` の再帰的な使い方の型が一致しません |
| the types of the recursive uses of `%s` do not match (a recursive function that takes a sum type value needs a type annotation) | `%s` の再帰的な使い方の型が一致しません (直和型の値を受け取る再帰関数には型注釈が必要です) |
| the type of the implementation of `%s` does not match | `%s` の実装の型が一致しません |
|  (write the spec version as "%s") |  (仕様の版は "%s" の形で書きます) |
|  (bindings not wrapped in `#ns` are allowed only in single-source mode) |  (`#ns` に包まない束縛の並びは、単独のソースのモードでだけ書けます) |
| end of input | 終端 |
| parentheses | 括弧 |
|    ;; required implementations:  |    ;; 必要な実装:  |
|    ;; implementation |    ;; 実装 |
|    ;; declaration |    ;; 宣言 |
| ;; type of main.main:  | ;; main.main の型:  |
| Type | 型 |
| ;; tests: %d, passed: %d | ;; %d 個中 %d 個成功 |
| the Test type is missing | Test 型がありません |
| %s: actual %s, expected %s | %s: 実際 %s, 期待 %s |
| <function> | <関数> |
| <type> | <型> |
| <%s #%d> | <%s の%d番目> |
| : not available in the browser version | : ブラウザ版では使えません |
| : the browser version cannot read files | : ブラウザ版ではファイルを読めません |
| : not a folder | : フォルダではありません |
| : cannot read | : 読めません |
| : is a folder (io.remove-file only removes files) | : フォルダです (io.remove-file はファイルだけを消します) |
| : a file with the same name exists | : 同じ名前のファイルがあります |
| : contains a name that is not valid UTF-8 | : UTF-8 として正しくない名前があります |
| : not valid UTF-8 | : UTF-8 として正しくありません |
| syntax error | 構文エラー |
| type error | 型エラー |
| runtime error | 実行時エラー |
| warning | 警告 |
| error | エラー |
| ;; definitions cleared | ;; 定義を捨てました |
| ;; expr: evaluate and print (run it if Io) / name : expr: define / :type expr / :defs / :reset / :quit | ;; 式: 評価して表示 (Io なら実行) / 名前 : 式: 定義 / :type 式 / :defs / :reset / :quit |
| ;; Rana %s (%s) REPL. :help for help, :quit to exit | ;; Rana %s (%s) の REPL。:help で使い方、:quit で終わる |
| Prelude | プレリュード |
|  ## Namespace `%s`  |  ## 名前空間 `%s`  |
| %s : Type  | %s : 型  |
| <input> | <入力> |
| <builtin %s> | <組み込み %s> |
| usage:  | 使い方:  |
