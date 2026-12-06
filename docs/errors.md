# 診断と実行時の失敗の番号

Rana が出す診断 (検査のエラーと警告) と実行時の失敗の一覧です (仕様 D65。文面は処理系が定める)。このファイルは `tools/gen_messages.py` が `src/msg/messages.tsv` から作ります。

- 番号の頭の文字は種類を表します。`E` は検査のエラー (字句、構文、型、名前、読み込み)、`W` は警告、`R` は実行時の失敗です。
- 番号は一度付けたら意味を変えません。使わなくなった番号は「廃止」として残し、別の意味に使い回しません。
- 文面は英語だけです (0.27.1)。出力の形は `ファイル:行:列: 種類 [番号]: 文面` で、種類は `syntax error`、`type error`、`runtime error`、`warning` のどれかです。
- `%s` や `%d` の部分には、名前、型、数などが入ります。

## E: 検査のエラー (終了コード 2)

| 番号 | 文面 | 分類 |
|---|---|---|
| E0101 | the invisible character U+%04X cannot be used in an identifier | 字句 |
| E0102 | unterminated string literal | 字句 |
| E0103 | invalid escape sequence (allowed:   \t \r \" \\ \u{XXXX}) | 字句 |
| E0104 | the source is not valid UTF-8 (byte 0x%02X) | 字句 |
| E0105 | U+%04X cannot be used as whitespace (whitespace is only space, tab, line feed and carriage return) | 字句 |
| E0106 | number literal `%s`: the denominator of the fraction is 0 | 字句 |
| E0107 | implementation limit: the exponent of the number literal `%s` is too large (the exponent of a Num literal must be at most %d in absolute value) | 字句 |
| E0108 | malformed number literal `%s` | 字句 |
| E0109 | `%s`: a token starting with `%` must have the form `%n` (a decimal number without a leading 0) | 字句 |
| E0201 | an expression that is not a binding appears to the left of `,` | 構文 |
| E0202 | the `(` of the %s has no matching `)` | 構文 |
| E0203 | `)` expected | 構文 |
| E0204 | write the sugar name and `(` right after `#` without spaces (e.g. `#list(1 2)`) | 構文 |
| E0205 | the `\` has no matching `,` | 構文 |
| E0206 | no argument types after `\` | 構文 |
| E0207 | `_` is a reserved symbol and cannot be the name of a definition | 構文 |
| E0208 | `%s` is a positional reference and cannot be the name of a definition | 構文 |
| E0209 | the binding `%s :` has no matching `,` | 構文 |
| E0210 | `,` expected after `#derive( ... )` | 構文 |
| E0211 | `#ns` can only appear at the top of a source or directly inside another `#ns` | 構文 |
| E0212 | `#deprecated` can only appear directly inside a namespace | 構文 |
| E0213 | `#extern` can only appear directly inside a namespace | 構文 |
| E0214 | `#project` can only appear at the top of a source | 構文 |
| E0215 | `,` expected after `#as( ... )` | 構文 |
| E0216 | the destructuring binding `( ... ) :` has no matching `,` | 構文 |
| E0217 | `,` expected after `#sum( ... )` | 構文 |
| E0218 | the inside of `#sum` must start with `TypeName : ...` | 構文 |
| E0219 | `:` expected after the type name in `#sum` | 構文 |
| E0220 | the `(` of `#sum` has no matching `)` | 構文 |
| E0221 | write a constructor as `(name Type...)` | 構文 |
| E0222 | constructor name expected | 構文 |
| E0223 | the `(` of the constructor has no matching `)` | 構文 |
| E0224 | the `(` of `#derive` has no matching `)` | 構文 |
| E0225 | inside `#derive`, list a type name followed by names with implementations | 構文 |
| E0226 | `#derive` needs a type name | 構文 |
| E0227 | the inside of `#ns` must start with the namespace name | 構文 |
| E0228 | write `#deprecated` as `#deprecated(name "description")` | 構文 |
| E0229 | write `#extern` as `#extern(name (Type) "module file" "function name")` | 構文 |
| E0230 | a source written as a bare sequence of bindings cannot contain `#ns` or `#project` (bare bindings and `#ns` / `#project` cannot be mixed in one source) | 構文 |
| E0231 | a destructuring binding cannot appear directly inside a namespace (define each name with an accessor function instead) | 構文 |
| E0232 | a `\` binding cannot appear directly inside a namespace | 構文 |
| E0233 | no binding after `,` inside the namespace | 構文 |
| E0234 | no binding after `,` | 構文 |
| E0235 | the `(` of `#ns` has no matching `)` | 構文 |
| E0236 | a namespace can only contain definitions, type annotations, type definitions, `#sum`, `#derive`, `#as`, `#deprecated`, `#extern` and `#ns` (no trailing expression) | 構文 |
| E0237 | `,` or the end of the source expected after a binding | 構文 |
| E0238 | `,` or `)` expected after a binding inside a namespace | 構文 |
| E0239 | write `#as` as `#as(namespace alias)` | 構文 |
| E0240 | the `(` has no matching `)` | 構文 |
| E0241 | empty parentheses cannot be used as a pattern | 構文 |
| E0242 | the `(` of `#case` has no matching `)` | 構文 |
| E0243 | write a `#case` arm as `(pattern , body)` | 構文 |
| E0244 | write a `#case` arm as `(pattern , body)` (the `,` is missing) | 構文 |
| E0245 | `)` expected at the end of the `#case` arm | 構文 |
| E0246 | `#case` needs at least one arm | 構文 |
| E0247 | a binding `name :` cannot appear in the middle of a function application | 構文 |
| E0248 | `#%s` can only appear where a binding is expected | 構文 |
| E0249 | the `(` of the sugar has no matching `)` | 構文 |
| E0250 | unexpected end of expression | 構文 |
| E0251 | `%s` is not allowed here (an expression is expected) | 構文 |
| E0252 | unexpected token `%s` | 構文 |
| E0253 | a `#project` value must be a string or a `#list` of strings | 構文 |
| E0254 | write the inside of `#project` as a sequence of `(item value)` | 構文 |
| E0255 | the `#project` item has no name | 構文 |
| E0256 | `#project` has no item `%s` (allowed: spec sources entry) | 構文 |
| E0257 | the `#project` item `%s` is duplicated | 構文 |
| E0258 | write a `#project` item as `(item value)` | 構文 |
| E0259 | only `#ns( ... )` and `#project( ... )` can appear at the top of a source%s | 構文 |
| E0260 | `,` or the end of the source expected after `#ns( ... )` | 構文 |
| E0261 | a source needs at least one `#ns( ... )` or `#project( ... )` | 構文 |
| E0301 | invalid namespace name in `#as` | 構文糖 |
| E0302 | the target of `#as`, `%s`, is not a namespace (write the full name from the root) | 構文糖 |
| E0303 | the alias `%s` must start with a lowercase ASCII letter and must not contain `.` | 構文糖 |
| E0304 | the key %s appears twice in `#map` (literal keys with the same value are not allowed) | 構文糖 |
| E0305 | each `#map` entry must contain exactly two atoms, a key and a value | 構文糖 |
| E0306 | write each `#map` entry as two atoms in parentheses, like `(key value)` | 構文糖 |
| E0307 | the element %s appears twice in `#set` (literal elements with the same value are not allowed) | 構文糖 |
| E0308 | the `}` in `#fmt` has no matching `{` (write a literal `}` as `}}`) | 構文糖 |
| E0309 | unclosed `{` in `#fmt` | 構文糖 |
| E0310 | `{ }` in `#fmt` can contain only a single name (no function application or spaces) | 構文糖 |
| E0311 | no name inside `{ }` in `#fmt` | 構文糖 |
| E0312 | no name after `{` in `#fmt` | 構文糖 |
| E0313 | a literal cannot appear inside `{ }` in `#fmt` (write a name) | 構文糖 |
| E0314 | `_` cannot appear inside `{ }` in `#fmt` (write a name) | 構文糖 |
| E0315 | a type name cannot appear inside `{ }` in `#fmt` (write a value name) | 構文糖 |
| E0316 | `#fmt` takes exactly one string literal | 構文糖 |
| E0317 | `#sum` can only appear directly inside a namespace | 構文糖 |
| E0318 | `#derive` can only appear directly inside a namespace | 構文糖 |
| E0319 | an unnamed `#( ... )` cannot be used here (it is only for named arguments after `\`) | 構文糖 |
| E0320 | `#%s` needs an initial value | 構文糖 |
| E0321 | `#then` needs a first value | 構文糖 |
| E0322 | `#io` needs a first value | 構文糖 |
| E0323 | invalid regular expression (invalid-regex): %s | 構文糖 |
| E0324 | `#re` takes exactly one string literal | 構文糖 |
| E0325 | the `#bytes` element %s is not an integer from 0 to 255 | 構文糖 |
| E0326 | `#bytes` elements must be integer literals from 0 to 255 | 構文糖 |
| E0327 | there is no sugar `#%s` (available: #list #array #map #set #bytes #pipe #pipef #then #io #re #fmt #case #new #copy) | 構文糖 |
| E0328 | the named argument `%s` must not contain `.` | 構文糖 |
| E0329 | the named argument `%s` has no type (write `#(%s _)` to let it be inferred) | 構文糖 |
| E0330 | the named argument `%s` must start with a lowercase ASCII letter | 構文糖 |
| E0331 | write a named argument as `#(name Type)` | 構文糖 |
| E0332 | the named field `%s` has no type | 構文糖 |
| E0333 | the field name `%s` must not contain `.` | 構文糖 |
| E0334 | duplicate field name `%s` | 構文糖 |
| E0335 | named and unnamed fields cannot be mixed in the constructor `%s` | 構文糖 |
| E0336 | the type name in `#sum` must start with an uppercase letter | 構文糖 |
| E0337 | `#sum` needs at least one constructor | 構文糖 |
| E0338 | the constructor name `%s` must start with a lowercase ASCII letter | 構文糖 |
| E0339 | the constructor name `%s` must not contain `.` | 構文糖 |
| E0340 | duplicate constructor name `%s` | 構文糖 |
| E0341 | the type `%s` in `#derive` is not defined with `#sum` | 構文糖 |
| E0342 | the type `%s` has a field of function type, so `%s` cannot be derived for it | 構文糖 |
| E0343 | `#derive` can only create `=`, `show`, `display` and `<` (not `%s`) | 構文糖 |
| E0344 | the alias `%s` is defined twice in the same namespace | 構文糖 |
| E0345 | the namespace name `%s` must start with a lowercase ASCII letter and must not contain `.` | 構文糖 |
| E0401 | `%s`: `%` must be followed by a decimal number without a leading 0 | 型 |
| E0402 | %s: `%s` and `%s` do not match | 型 |
| E0403 | %s: where `%s` is expected, a value of type `%s` cannot be used%s | 型 |
| E0404 | %s: the annotation `%s` and the definition `%s` do not match%s | 型 |
| E0405 | the alias `%s` contains itself; define recursive types with `Sum` | 型 |
| E0406 | the type `%s` is not defined | 型 |
| E0407 | the type `%s` takes %d arguments (%d given) | 型 |
| E0408 | `%n` in a type list is not supported during 0.x (it can only be used inside a type definition) | 型 |
| E0409 | there is no argument for `%s` | 型 |
| E0410 | `%s` can only be used on the right-hand side of a type definition | 型 |
| E0411 | `->` needs argument types and a return type | 型 |
| E0412 | the type variable `%s` cannot be used here | 型 |
| E0413 | invalid type expression | 型 |
| E0414 | `%n` in a type list is not supported during 0.x | 型 |
| E0415 | `%s` is a core type of the language and cannot be defined | 型 |
| E0416 | only `Type` is supported as a parameter of a type definition | 型 |
| E0417 | `Sum` needs at least one `(Fields ...)` | 型 |
| E0418 | write the arguments of `Sum` as `(Fields ...)` | 型 |
| E0419 | the type `%s` is defined twice in the same namespace | 型 |
| E0420 | applying arguments to a value that is not a function (type `%s`) | 型 |
| E0431 | `#extern`: the type is nested too deeply | #extern |
| E0432 | `#extern`: only Num, Bytes, Float, Text and types defined with #sum can be passed (`%s` cannot) | #extern |
| E0433 | `#extern`: the type must be concrete (no type variables) | #extern |
| E0434 | `#extern`: the type must be a function type or a non-function `Io a` | #extern |
| E0435 | `#extern`: the module `%s` imports `%s.%s`, which cannot be provided (only WASI 0.1 imports are provided) | #extern |
| E0436 | `#extern`: the module `%s` has imports, so `%s` must be declared with an Io return type | #extern |
| E0437 | `#extern`: the module `%s` does not export the function `%s` | #extern |
| E0441 | `_` is a reserved symbol and cannot be used as a value | 名前 |
| E0442 | there is no argument for `%s` (there are %d arguments) | 名前 |
| E0443 | `%s` cannot be used outside a lambda | 名前 |
| E0444 | using the type name `%s` as a value is not supported during 0.x | 名前 |
| E0445 | `%s` is a private name (it starts with `_`) and cannot be referenced from outside the namespace `%s` | 名前 |
| E0446 | there is no accessor `%s` (it is not created because the field is not shared by all constructors; use `#case`) | 名前 |
| E0447 | the name `%s` is not defined | 名前 |
| E0448 | the type annotation `%s` is not immediately followed by a definition of the same name | 名前 |
| E0449 | the binding name `%s` must not contain `.` | 名前 |
| E0450 | the definition name `%s` must not contain `.` (`.` only separates namespaces in full names) | 名前 |
| E0451 | the type annotation `%s` is not immediately followed by a definition of `%s` (the next binding is `%s`) | 名前 |
| E0452 | `%s` is defined twice | 名前 |
| E0453 | in the namespace `%s`, `%s` is defined twice | 名前 |
| E0454 | there are two namespaces named `%s` | 名前 |
| E0455 | `#deprecated`: the namespace `%s` has no `%s` directly inside it | 名前 |
| E0456 | `#deprecated`: `%s` is marked `#deprecated` twice | 名前 |
| E0457 | the entry point `main.main` (`main` in the namespace `main`) is missing | 名前 |
| E0458 | the entry point `%s` is missing | 名前 |
| E0459 | type variables remain in the entry point `%s`, so implementations cannot be selected (required: %s) | 名前 |
| E0461 | inside an implementation of `%s`, it cannot call itself at a different type (polymorphic recursion; see the spec section on polymorphic recursion) | 実装 |
| E0462 | resolving the implementation of `%s` does not terminate (the type required by the implementation is not smaller than the original type) | 実装 |
| E0463 | no implementation of `%s` matches the type `%s` (it matches none of the implementation types) | 実装 |
| E0464 | `%s`: type variables remain in the type `%s`, so no implementation can be selected | 実装 |
| E0465 | `%s`: the type `%s` is not an instance of any implementation type, so no implementation can be selected | 実装 |
| E0466 | `%s` has no implementation for the type `%s` | 実装 |
| E0467 | `%s`: the type `%s` matches %d implementations, and one cannot be chosen | 実装 |
| E0468 | `%s`: the type `%s` is ambiguous, so no implementation can be selected | 実装 |
| E0469 | `%s` has two implementations for the type `%s` (see the spec section on coherence) | 実装 |
| E0470 | `%s`: the implementation `%s` overlaps with the implementation `%s` (see the spec section on coherence) | 実装 |
| E0471 | the declaration of a name with implementations needs type variables | 実装 |
| E0472 | `%s` is already declared | 実装 |
| E0473 | the prelude definition of `%s` is not an implementation | 実装 |
| E0474 | only some of the definitions of `%s` are implementations | 実装 |
| E0475 | the declaration of `%s`, a name with implementations, needs type variables (a type annotation not followed by a definition is a declaration) | 実装 |
| E0476 | `%s`, a name with implementations, is already declared with the same type | 実装 |
| E0477 | `%s` is not a name with implementations | 実装 |
| E0478 | the definition created by `#derive` is not an implementation of `%s` | 実装 |
| E0479 | in the namespace `%s`, `%s` is defined twice (`%s` is declared, and this definition is not an implementation) | 実装 |
| E0480 | only some of the definitions after the annotation of `%s` are implementations (either all or none of them must be implementations) | 実装 |
| E0481 | the constructor `%s` has %d fields (the pattern has %d) | パターン |
| E0482 | `%s` in the pattern is a constructor name hidden by a local binding, so it cannot be used as a variable either | パターン |
| E0483 | `%s` in the pattern is not a constructor | パターン |
| E0484 | invalid pattern (allowed: `_`, variables, literals, `(constructor pattern...)`) | パターン |
| E0485 | `(%s)`: `%s` is a constructor name, so the short form cannot be used; write `(%s other-name)` | パターン |
| E0486 | write only one pattern for the field `%s` | パターン |
| E0487 | the constructor `%s` has no field `%s` | パターン |
| E0488 | named and positional fields cannot be mixed in a pattern for the constructor `%s` | パターン |
| E0489 | the field `%s` appears twice in the pattern | パターン |
| E0490 | `%s` in the pattern is hidden by a local binding, so it cannot be used as a constructor | パターン |
| E0491 | `%s` in the pattern is not a constructor defined with `#sum` | パターン |
| E0492 | a top-level pattern cannot be just the variable `%s` (this guards against misspelled constructor names; refer to the value itself by the name of the scrutinee) | パターン |
| E0493 | invalid pattern | パターン |
| E0494 | the variable `%s` is used twice in one arm | パターン |
| E0495 | constructors of different types, `%s` and `%s`, appear in the same position | パターン |
| E0496 | constructors and literals are mixed in the same position | パターン |
| E0497 | `#case` does not handle the case `%s` | パターン |
| E0498 | `#case` does not handle all cases | パターン |
| E0499 | write the left side of a destructuring binding as `(constructor pattern...)` | パターン |
| E0500 | a destructuring pattern cannot contain literals (use `#case` when the value might not match) | パターン |
| E0501 | the type of the constructor `%s` in the destructuring pattern has %d constructors (only irrefutable patterns are allowed; use `#case`) | パターン |
| E0511 | write the fields of `#%s` as `(field expression)` | #new と #copy |
| E0512 | `#%s` can only be used with constructors that have named fields (the fields of `%s` have no names) | #new と #copy |
| E0513 | `#%s`: `%s` is not a constructor defined with `#sum` | #new と #copy |
| E0514 | `#%s` must start with a constructor name | #new と #copy |
| E0515 | `#%s`: the field `%s` is given twice | #new と #copy |
| E0516 | `#new` needs a constructor name | #new と #copy |
| E0517 | `#new`: the constructor `%s` is missing the field `%s` | #new と #copy |
| E0518 | the field `%s` is not shared by all constructors of the type (there is no accessor `%s.%s`), so `#copy` cannot change it | #new と #copy |
| E0519 | write `#copy` as `#copy(constructor value (field expression)...)` | #new と #copy |
| E0601 | implementation limit: the expression is nested too deeply to check (split deeply nested parentheses, long #pipe / #pipef / #then / #io chains, or #case with many arms) | プロジェクトと読み込み |
| E0602 | there are two `#project`s (write it in only one of proj.rncl or main.rncl) | プロジェクトと読み込み |
| E0603 | both proj.rncl and main.rncl contain `#project` | プロジェクトと読み込み |
| E0604 | `#project` sources: the folder `%s` does not exist | プロジェクトと読み込み |
| E0605 | `#project` sources: `%s` does not exist | プロジェクトと読み込み |
| E0606 | `#project` sources: `%s` is not a .rncl file | プロジェクトと読み込み |
| E0607 | the source contains an unpaired surrogate (U+%04X) | プロジェクトと読み込み |
| E0701 | the module `%s` uses ABI version %d (ranuncula_abi_version); Rana supports %d | 拡張のモジュール |
| E0702 | the module `%s` does not export ranuncula_abi_version : () -> i32, which returns its ABI version | 拡張のモジュール |
| E0703 | cannot call ranuncula_abi_version of the module `%s`: %s | 拡張のモジュール |
| E0704 | cannot read the module file `%s` | 拡張のモジュール |
| E0705 | cannot load the module file `%s` as wasm: %s | 拡張のモジュール |
| E0801 | unknown option: %s | コマンドライン |
| E0802 | invalid value for --max-memory: %s | コマンドライン |
| E0803 | cannot read the file: %s | コマンドライン |
| E0804 | no .rncl files to load | コマンドライン |
| E0805 | the value of --lang must be en or ja: %s | 廃止 (0.27.1。--lang をなくした) |
| E0999 | internal error (checking): %s | 内部エラー |

## W: 警告

| 番号 | 文面 | 分類 |
|---|---|---|
| W0001 | %s is deprecated. %s | 警告 |
| W0002 | the new binding of `%s` hides `%s`, a name with implementations (the implementations of the original name are unchanged) | 警告 |
| W0003 | the type `%s` hides the type `%s` of the initial environment (the name refers to this definition) | 警告 |
| W0004 | the name `%s` hides the name `%s` of the initial environment (the name refers to this definition) | 警告 |
| W0005 | the namespace `%s` hides the namespace `%s` of the initial environment (`%s.x` refers to names in this namespace) | 警告 |
| W0006 | the alias `%s` hides the namespace with the same name (`%s.x` refers to names through the alias) | 警告 |
| W0007 | the exponent %s of `^` is not an integer (it is truncated to %s; use math.pow for approximate powers) | 警告 |
| W0008 | this arm is unreachable (an earlier arm always matches first) | 警告 |
| W0009 | write `#derive` in the namespace that defines the type `%s` (here it becomes an orphan implementation and is not selected automatically) | 警告 |
| W0010 | the `#project` spec "%s" differs from the spec version %s that Rana implements%s | 警告 |
| W0011 | the `#project` in this source is ignored (write `#project` in proj.rncl or main.rncl) | 警告 |
| W0012 | the `#project` in the source is ignored (in single-source mode only that source is read) | 警告 |

## R: 実行時の失敗 (終了コード 3)

| 番号 | 文面 | 分類 |
|---|---|---|
| R0001 | out of memory | 実行時の失敗 |
| R0002 | out of memory (the value to display is nested too deeply) | 実行時の失敗 |
| R0003 | out of memory (%s) | 実行時の失敗 |
| R0004 | the value requires its own result to be computed (infinite loop) | 実行時の失敗 |
| R0005 | tried to apply arguments to a value that is not a function | 実行時の失敗 |
| R0006 | a sum type value did not call any arm | 実行時の失敗 |
| R0007 | the bytes returned by the wasm function %s do not match the declared type | 実行時の失敗 |
| R0008 | the wasm function %s trapped: %s | 実行時の失敗 |
| R0999 | internal error: %s | 内部エラー |

