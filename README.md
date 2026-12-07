# Ranuncula

Ranuncula is a programming language. Rana is the name of its implementation and tools (this repository), and is also used as a short name for the language. The command is `rana` and source files use the extension `.rncl`.

The Ranuncula reference ([docs/reference.typ](docs/reference.typ)) defines both the language and Rana. This is version 0.1.0 (Ranuncula 0.1 Beta).

## Versions

Ranuncula and Rana share one version, `0.n.x` until 1.0 (reference "Versioning"). `n` goes up with a release that changes the language (the contents of the reference), and `x` goes back to 0. `x` goes up with a release that fixes only Rana (bug fixes, tool improvements) and leaves the reference unchanged. The reference's version is `0.n`, and `rana --version` prints both, as in `rana 0.1.0 (Ranuncula 0.1 Beta)`. The `spec` item of `#project` is compared with `0.n` of the running Rana, and a different value gives the warning W0010. Releases are tagged `v0.1.0`, `v0.1.1`, `v0.2.0` and so on; a `v*` tag runs the release workflow.

Before 0.1 (Beta), the language specification and Rana had separate documents and versions; that period is called Draft. The specification went from Draft 0.1.0 to Draft 0.28, and Rana's versions were the specification's version plus a revision count (the last one was 0.28.0). Draft version numbers are counted separately from the versions since 0.1 (Beta), so Draft 0.28 is not newer than 0.1; the language of 0.1 is the same as Draft 0.28. The Draft-period specifications are kept in [docs/draft/](docs/draft/), and the Draft-period Rana tags are renamed with the prefix `draft/` (such as `draft/rana-v0.22.0`), which the release workflow does not run on. In this README, a version written as `0.27`, `0.28` and so on (as in "added in 0.27") is a Draft-period version, while `Dnn`, `Nnn` and `A-n` are the numbers of design decisions and questions, counted through both periods.

## Usage

Requires OCaml 4.14 or later, dune 3, zarith (for arbitrary-precision integers) and Rust (cargo, to run wasm extensions). During the build, cargo builds `wasmhost/` (a library wrapping wasmtime) and Rana links it statically. The first build fetches the dependent crates from crates.io and takes a while (several minutes). cargo's output goes to `_cargo/` in the repository.
Tested with 4.14.1 and 5.5.2.

With Nix, the devshell provides OCaml, dune, zarith, cargo, rustc, ocaml-lsp, ocamlformat and utop.

```bash
nix develop
```

```bash
nix build
```

Without Nix (Ubuntu):

```bash
sudo apt-get install ocaml-nox ocaml-dune libzarith-ocaml-dev cargo
```

```bash
dune build
```

A program consists of sources that contain `#ns(name ...)` (namespaces) and `#project(...)`. The entry point is `main.main` (can be changed with `entry` in `#project`). If `main.main` has type `Io a`, its input and output are executed.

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

| Usage | Description |
|---|---|
| `rana [run]` | Treats the current folder as the project folder, loads sources as in the reference section "Sources to load" (`#project` in `proj.rncl` or `main.rncl`; otherwise the `.rncl` files directly in the folder), evaluates `main.main` and prints it. If its type is `Io`, executes it |
| `rana [run] FILE [ARG...]` | Loads only the given file. A `#project` in that file is ignored with a warning (N56). The project folder (the base of `#extern` paths) is the folder that contains the file (D49) |
| `rana [run] -e SOURCE [ARG...]` | Gives the source directly (a Rana extension). The project folder is the current folder. As with a single file, this is single-source mode (a sequence of bindings not wrapped in `#ns` is allowed; N81) |
| `rana [run] -- ARG...` | Passes arguments to the program without giving a file |
| `rana [run] --max-memory SIZE ...` | Memory limit (`512M`, `2G`, etc.; `0` means no limit). Can also be set with the environment variable `RANA_MAX_MEMORY`. The default is half of physical memory |
| `rana check ...` | Does not execute; prints the types of the definitions (including implementations and required dictionaries) with their full names |
| `rana test ...` | Evaluates the top-level definitions of type `Test` in all namespaces and prints the results with full names. Exit codes are in the table below (D57) |

Errors and warnings go to standard error in the form `file:line:col: kind [code]: text` (example: `main.rncl:3:8: type error [E0447]: the name \`nothing\` is not defined`).

**Diagnostic codes (0.27, D65)**: every diagnostic (check errors, warnings) and every runtime failure has a code. `E` is a check error (exit code 2), `W` a warning, `R` a runtime failure (exit code 3); the 4 digits are a serial number per category (`E01xx` lexical, `E02xx` syntax, `E03xx` sugar, `E04xx`-`E05xx` types, names, implementations and patterns, `E06xx` loading, `E07xx` extension modules, `E08xx` command line, `E0999` and `R0999` internal errors). A code never changes meaning once assigned; codes no longer used are kept as retired (0.27.1 removed `--lang` and retired `E0805`). All text Rana prints is English (0.27.1), including `rana test` result lines, `test.eq` failure reasons, `io-error` descriptions and the display of values without `show` (`<function>`). The list (code, text, category) is [docs/errors.md](docs/errors.md). The table of codes and texts is `src/msg/messages.tsv`; `python3 tools/gen_messages.py` generates `docs/errors.md`. It also checks that the `Msg.p "code" "text"` calls in the sources match the table, and that string literals in the sources contain no non-ASCII characters.

**Passing arguments (D49)**: options for rana itself (commands such as `run`, and `--max-memory`) go before the file (or `-e SOURCE`, `--`). Everything after the file, including words starting with `-` and `--`, is passed unchanged to the program, which receives them in order through `io.args`. The options for rana and the file name are not included in `io.args`.

```bash
rana run --max-memory 1G tool.rncl input.txt --verbose
```

In this example `io.args` is `#list("input.txt" "--verbose")`. A `#!` line at the start of a source is a comment (D50), so a file starting with `#!/usr/bin/env -S rana run` can be run directly once it is executable (`./tool.rncl input.txt`).

**Exit codes (D49)**

| Exit code | Meaning |
|---|---|
| 0 | Finished normally |
| 1 | The `n` of `io.exit n` was outside 0-255. A test failed in `rana test` (D57) |
| 2 | Not executed because of a check-stage error (syntax error, type error, non-exhaustive `#case`, unreadable extension module, etc.). Command-line errors and unreadable source files also give 2 |
| 3 | Stopped by a runtime failure (out of memory, a value that needs its own result, a trap inside an extension, etc.). In `rana test`, a runtime failure during the evaluation of a test (the other tests are still evaluated and reported; this takes precedence over test failures, D57) |
| `n` | `io.exit n` (0-255) |

## Tools (outside the reference)

### rana fmt

```bash
rana fmt main.rncl lib.rncl
```

```bash
rana fmt --check *.rncl
```

| Usage | Description |
|---|---|
| `rana fmt FILE...` | Formats the files in place |
| `rana fmt` | Formats standard input to standard output |
| `--check` | Does not rewrite. Prints the names of files that need formatting and exits with 1 (0 if none, 2 on a syntax error) |
| `--no-break` | Does not add line breaks between parallel elements (only aligns at the original line breaks) |

Rules (`src/fmt.ml`):
- One space between tokens. No space right after `(` or right before `)`. Line breaks of the original source are kept (at most one blank line); the indent after a line break is the indent of the line that opened the bracket + 2. A `)` at the start of a line is aligned with the indent of the line that opened the bracket.
- Sugars with parallel elements (`#case` arms, the stages of `#pipe` `#pipef` `#then` `#io`, the elements of `#list` `#array` `#set`, the pairs of `#map`, the fields of `#new` `#copy`, the constructors of `#sum`) put one element per line when there are 2 or more elements, aligning the second and later elements with the column of the first. The value of `#case`, the constructor of `#new`, the original value of `#copy` and the type name of `#sum` stay on the same line as the first element.
- The elements of `#bytes` keep their original line breaks; no breaks are added (0.28). Lines broken in the original are aligned with the column of the first element.
- Column widths are counted per grapheme cluster; a cluster containing a character whose East_Asian_Width is W or F counts as 2 (the table is generated from Unicode 18.0 `EastAsianWidth.txt` by `tools/gen_unicode.py`).
- All comments are kept, including the number of spaces before an end-of-line comment. An end-of-line comment is always followed by a line break. A leading BOM and a `#!` line are kept as they are.
- The token sequence and the `#name(` forms are not changed, so the syntax tree does not change. `tests/fmt_test.ml` checks, for all test sources, examples, the prelude and the code examples in the reference (`docs/reference.typ`), that the syntax tree does not change and that formatting twice gives the same result (idempotence).

- Long lines are not wrapped. Line breaks are only added for the parallel elements above. There is no line length setting.
- The only options are `--check` and `--no-break` (the indent width is fixed at 2).

From an editor (such as Helix's `formatter`), call it without a file name. It formats standard input to standard output. A source with a syntax error is not formatted: nothing is written to standard output and the exit code is 2.

Limitations:
- Line endings become LF (CRLF becomes LF). Tabs become spaces.
- Spaces after an end-of-line comment are removed.

### rana lsp

```bash
rana lsp
```

An LSP (Language Server Protocol) server over standard input and output. JSON-RPC and JSON reading and writing are implemented in the repository (`bin/lsp.ml`, `bin/json.ml`; to avoid adding library dependencies). All text is English.

| Feature | Description |
|---|---|
| Diagnostics (`textDocument/publishDiagnostics`) | Checks on open and on change and reports errors and warnings. `code` is the diagnostic code (`E0447` etc.), `severity` is 1 for errors and 2 for warnings, `source` is `rana` |
| hover | The type of the name and the `;;;` description just before its definition |
| Go to definition | Namespace names (including in other files, through `#as` aliases), bindings inside expressions, variables in `#case` patterns, named lambda parameters. Names in the initial environment give `null` |
| Completion | Names visible at the position (bindings inside expressions, names in the same namespace, namespace names, names in the initial environment). After a trailing `.`, as in `list.`, the names in that namespace (including `#as` aliases). Names in the initial environment and namespace names carry their types |
| Formatting (`textDocument/formatting`) | The same result as `rana fmt`. `null` on a syntax error |

- Positions: at `initialize`, if the client lists `utf-8` in `capabilities.general.positionEncodings`, columns are UTF-8 bytes; otherwise they are UTF-16 code units (the LSP default). The chosen encoding is returned as `positionEncoding`.
- Loading: from the opened file, searches upward for the nearest folder that contains `proj.rncl` or `main.rncl`; such a folder is a project even if neither file has `#project` (then the project loads the `.rncl` files directly in the folder, as `rana check` does). If the file is one of the files the project loads, the whole project is checked in project mode. Otherwise (for example a file in a subfolder, or a file not listed in `#project` `sources`) only that file is checked in single-source mode. A folder with neither `proj.rncl` nor `main.rncl` is not treated as a project, even though `rana check` run there would read all of its `.rncl` files.
- Unsaved changes (the editor buffer contents) are used for checking.
- While changes keep coming, nothing is checked. A check runs 0.3 seconds after the last change if no further input arrives (changeable with `--delay seconds`; before hover, go to definition and completion, it checks without waiting).
- When a syntax error prevents reading, hover and completion are answered from the last successful check.
- When a check stops at an error, the definitions checked before the error get their new types, and the others keep the types of the previous check (used by hover and completion).
- If the environment variable `RANA_LSP_LOG` is set, the time taken by each check is written to standard error.

Speed (a single 10,000-line source): `rana check` takes 0.31 seconds. `rana lsp` takes 0.37-0.5 seconds to check one change, 1 millisecond for hover and 39 milliseconds for completion (2565 items).

### rana repl

```bash
rlwrap rana repl
```

Wraps the input in `#ns(main ...)`, evaluates it and prints the result (use `rlwrap` or similar for line editing and history).

- `name : expr` (several can be separated by `,`) and `#sum(...)` are remembered as definitions and can be used in later inputs. Redefining a name drops the earlier input that contained the previous definition. Write a type declaration and its implementations in a single input.
- Any other input is evaluated as an expression by making it `main.main`. If its type is `Io`, it is executed.
- Continuation lines (`....>`) are read until brackets and strings are closed, and while a line ends with `,`.
- `:type expr` shows the type, `:defs` the remembered definitions, `:reset` drops the definitions, `:quit` (or end of input) exits.
- Error positions are the line and column in the wrapped source (`<repl>`).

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

Writes, as Markdown, the `;;;` comments on the lines directly before each definition, together with the definition's name and type (shown as in `rana check`). Without a file, reads the sources of the current folder. For `#sum`, the constructor types are also shown. Private names starting with `_` are shown only with `--with-private`. A source without `main.main` (a library) can also be read. `--prelude` shows the names and types of the prelude (the prelude has no `;;;` descriptions yet).

### Editors

The tree-sitter grammar and queries (highlighting, indentation, text objects, locals) are in [rei78-4e/tree-sitter-ranuncula](https://github.com/rei78-4e/tree-sitter-ranuncula). Put `rana` on your `PATH`.

#### Helix

Add the following to `~/.config/helix/languages.toml`. How to fetch the grammar and where to put the queries is described in the tree-sitter-ranuncula README.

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

eglot is built in since Emacs 29. Add the following to `init.el`.

```elisp
(define-derived-mode ranuncula-mode prog-mode "Ranuncula"
  (setq-local comment-start ";; "))
(add-to-list 'auto-mode-alist '("\\.rncl\\'" . ranuncula-mode))
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs '(ranuncula-mode "rana" "lsp")))
(add-hook 'ranuncula-mode-hook #'eglot-ensure)
```

Format with `M-x eglot-format-buffer`.

#### VS Code

VS Code has no built-in way to use an arbitrary LSP server through settings alone. `editors/vscode/` in this repository contains a minimal extension that only starts `rana lsp` (using [vscode-languageclient](https://code.visualstudio.com/api/language-extensions/language-server-extension-guide)).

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
code --install-extension rana-ranuncula-0.1.0.vsix
```

If `rana` is not on your `PATH`, set `ranuncula.ranaPath` to the location of the executable. Format with "Format Document". There is no highlighting (the extension has no TextMate grammar).

Alternatively, a generic LSP client extension ([vscode-glspc](https://github.com/llllvvuu/vscode-glspc), [vscode-lsp-config](https://github.com/pepebecker/vscode-lsp-config)) can be configured with the command `rana` and the argument `lsp`.

## Browser version

The wasm version loaded by the playground. It is built with wasm_of_ocaml and used through the default export of the ES module `rana.js`.

```js
import rana from "./rana.js";
const r = rana.run(source, { stdin: "", args: [], maxMemoryBytes: 256 * 1024 * 1024 });
// r = { events: [{ stream: "out" | "err", text }], exitCode, value, diagnostics }
```

| Function | Result |
|---|---|
| `run(source, { stdin, args, maxMemoryBytes })` | `{ events, exitCode, value, diagnostics }`. `value` is the display of `main.main` when it is not `Io`, and `null` when it is `Io` |
| `check(source)` | `{ diagnostics }` |
| `test(source)` | `{ results: [{ name, pass, message }], exitCode, diagnostics }` |
| `tokenize(source)` | `[{ from, to, kind }]`. kind is one of comment, doc-comment, string, escape, number, type, sugar, positional, wildcard, private, identifier, symbol. Negative number literals (`-3`, `~3`) are number; `-x` and `-` are identifier. `#map`, `#set`, `#bytes` and `#fmt` are sugar. Fractions (`1/3`) and `Float` with the suffix `f` (`0.1f`) are number. Inside the string of `#fmt("...")`, `{` and `}` are sugar, `{{` and `}}` are escape, and the name in `{name}` has the kind of a name (identifier, positional, etc.) |
| `version`, `languageVersion` | `"0.1.0"`, `"Ranuncula 0.1 Beta"` (`languageVersion` was `specVersion` up to Draft 0.28) |

- A diagnostic is `{ severity: "error" | "warning", message, from, to, code }`. `code` is the diagnostic code (`E0447` etc.; added in 0.27, D65; the other fields are unchanged). `message` has the form `kind [code]: text` and the text is English only (0.27.1). Positions are UTF-16 code units from the start of the source. Diagnostics without a position (runtime errors) have `from` and `to` set to 0.
- There is only one source, treated as `main.rncl` (`#project` is read too).
- Encoding: an unpaired surrogate in the source is a syntax error at its position (it is not replaced; N43). In `args` and `stdin`, each unpaired surrogate becomes one U+FFFD (N44). Only `tokenize` replaces them before splitting, so that it never stops.
- Input and output: `io.print`, `io.println`, `io.eprint` and `debug.trace` (D62; stream `"err"`) are appended to `events`. `io.read-line` and `io.read-all` read `stdin` (`io.read-line` removes only a trailing `\n` or `\r\n`, and keeps a `\r` not followed by `\n`; 0.27, N80), `io.read-all-bytes` reads `stdin` encoded as UTF-8, and `io.args` reads `args`. `io.exit` stops execution and returns `exitCode`. `io.now` uses `Date.now`, `io.monotonic` uses `performance.now`, `io.seed` uses `crypto.getRandomValues`. `io.read-file`, `io.write-file`, `io.read-bytes`, `io.write-bytes`, `io.list-dir`, `io.run`, `io.remove-file`, `io.make-dir`, `io.real-path` and `io.glob` give `err (io-error ...)`; `io.current-dir` gives `"/"`; `io.exists?`, `io.file?` and `io.dir?` give `false`; `io.env` gives `none`. `exitCode` is the same as the native exit code (2 for check-stage errors, 3 for runtime failures, D49). The result of `test` also has `exitCode` (D57).
- Extensions: a module with imports (WASI etc.) is an error at load time. Files cannot be read, so the only module usable with `#extern` is the standard regular-expression extension (`regex.wasm`).
- Memory limit (`maxMemoryBytes`, default 256MB): checked against JS heap usage (`process.memoryUsage().heapUsed` on Node.js, `performance.memory` on Chrome's main thread). Usage includes uncollected garbage, so the limit is the given value plus the usage at the start of execution, and execution ends with an out-of-memory error when it is exceeded 8 times in a row (checked every 65536 evaluation steps). Where usage cannot be measured (a browser Worker), it is estimated from the depth of the evaluation stack (512 bytes per frame). In that case deep recursion is stopped, but a program that builds large data without using the stack is not.
- The baseline usage for execution is taken when type checking ends and evaluation starts (so that garbage from checking is not counted against execution).
- When an expression nested too deeply (thousands of brackets, a long `#pipe`, etc.) overflows the wasm stack (RangeError), a diagnostic with code `E0601` (implementation limit: expression nested too deeply) is returned instead of an exception. The API can still be used afterwards.
- Extensions are loaded with the synchronous `WebAssembly.Module`, so it is meant to run inside a Worker.

Build and test (OCaml 4.14, dune 3.20 or later, js_of_ocaml, js_of_ocaml-ppx and wasm_of_ocaml-compiler 6.5.0, zarith, binaryen, Node.js 22 or later):

```bash
sh browser/build.sh dist
```

```bash
sh browser/test.sh dist
```

The outputs are `rana.js`, `rana_web.js` (the wasm_of_ocaml loader JS), `code-*.wasm` (the main module) and `regex.wasm`. When a release tag (of the form `v0.1.0`; see [Versions](#versions)) is pushed, CI (`.github/workflows/browser.yml`) builds and tests them and attaches them to the GitHub release.

It is built from the same sources as the native version; only the environment-dependent part (`src/platform/`) is swapped. The browser version's arbitrary-precision integers come from the `wasm-latest` branch of [ocaml-wasm/zarith_stubs_js](https://github.com/ocaml-wasm/zarith_stubs_js) (imported into `browser/vendor/` at a pinned commit), and `int` is 31 bits.

## Layout

| File | Contents |
|---|---|
| `src/msg/` | Texts of diagnostics and runtime failures (0.27, D65). `Msg.p` in `msg.ml` pairs a code with a text. `messages.tsv` (code, text, category) is the list; `tools/gen_messages.py` checks that it matches the sources |
| `src/lexer.ml` | Lexical analysis (reference "Lexical rules", including range comments and `;;;`) |
| `src/numlit.ml` | Forms of number literals (decimal, hexadecimal, binary, digit separators, exponents, fractions, suffix `f`). Shared by the lexer and `text.to-num` |
| `src/num.ml`, `src/rat.ml` | Arithmetic on `Num` (exact rationals, D61): truncation, floor, rounding, Euclidean division, powers, the `show` form, `num.to-fixed`, correctly rounded `num.to-float`. `rat.ml` is rationals over Z (reduced, positive denominator) |
| `src/xoshiro.ml` | The random generators xoshiro256\*\* and SplitMix64, and the rejection procedure of `random.int` (reference "Random numbers") |
| `src/parser.ml` | Parsing. The `,` matching rule is implemented directly by recursive descent (reference "Grammar") |
| `src/desugar.ml` | Expansion of syntax-stage sugars (`#list` `#array` `#map` `#set` `#bytes` `#fmt` `#pipe` `#pipef` `#then` `#io` `#re` `#( )` `#sum` `#derive` `#deprecated` `#extern` and the namespace `#ns`) and replacement of `#as` aliases (reference "Syntactic sugar") |
| `src/types.ml` | Type representation, unification (undoable) and generalization |
| `src/checker.ml` | Namespaces and name lookup, expansion of name-resolution-stage sugars (`#case` `#new` `#copy`, destructuring in bindings, exhaustiveness and unreachable-arm checks), telling declarations from implementations, type inference, implementation selection by type (including the orphan check), translation to dictionary passing, generation of the intermediate representation |
| `src/runtime.ml` | The intermediate representation and the call-by-need evaluator. Continuations are pushed onto an own array stack (variables are referenced as "the k-th slot, n frames out") |
| `src/io_exec.ml` | Interprets the `Io` value of `main.main` and performs the input and output |
| `src/extern.ml` | Value passing for wasm extensions (reference "Value passing format"), the function values of `#extern`, and the functions `regex.*` of the standard extension (regular expressions) |
| `src/highlight.ml` | Token splitting for highlighting (the browser version's `tokenize`; never stops on errors) |
| `src/fmt.ml` | Formatting for `rana fmt` |
| `src/pathfns.ml` | `path.*` and pattern matching for `io.glob` (D51) |
| `src/platform/` | The interface for the environment-dependent part (the dune virtual library `rana_platform`). `wasm.mli` (loading and calling extensions) and `sysio.mli` (clock, random, environment variables, files, `io.run`, memory usage) |
| `src/platform/native/` | The native implementation. `wasm.ml` and `wasm_stubs.c` (C stubs calling `wasmhost`), `sysio.ml` (Unix), `sys_stubs.c` (the clock for `io.monotonic`). Embeds the standard regular-expression extension |
| `src/platform/browser/` | The browser implementation. Extensions use the JS WebAssembly API; input and output follow the agreement with the playground |
| `browser/` | The browser version (wasm_of_ocaml): the entry `rana_web.ml`, the ES module `rana.js`, `build.sh`, `test.sh`, the tests run on Node.js (`browser/test/`), and `vendor/zarith_stubs_js` for arbitrary-precision integers |
| `wasmhost/` | A Rust library wrapping wasmtime and wasmtime-wasi (WASI 0.1) that exposes module loading and function calls as C functions |
| `stdext/regex/`, `stdext/regex.wasm` | Standard extension: regular expressions (a wasm32 module wrapping Rust's `regex`). `regex.wasm` is embedded into Rana at build time. Rebuild it with `stdext/build.sh` |
| `tests/ext/` | Sources of wasm modules for tests (`tests/ext/build.sh` builds them into `tests/cases/wasm_modules/`) |
| `src/prims.ml` | Built-in functions (`num.add` etc., the private API) and input/output handling |
| `src/grapheme.ml` | Splitting into grapheme clusters (UAX #29) |
| `src/unicode_data.ml` | Unicode 18.0 character property tables (generated; built by `tools/gen_unicode.py`) |
| `src/prelude.rncl` | The prelude (standard types, operators, `show`, tests; written in Ranuncula and embedded at build time) |
| `src/printer.ml` | Prints the value of the last expression according to its type |
| `src/driver.ml` | Overall flow, sources to load and `#project`, test execution, memory limit and GC settings |
| `bin/rana.ml` | The command line (`rana`) |
| `bin/tools.ml` | Tool commands (`rana fmt`, `rana repl`, `rana doc`) |
| `bin/lsp.ml`, `bin/json.ml` | `rana lsp` (the LSP server) and its JSON |
| `editors/vscode/` | A minimal VS Code extension using `rana lsp` |
| `tests/run_tests.ml` | Runs `tests/cases/*.rncl` and compares them with the expected results |
| `tests/fmt_test.ml` | Expected results of `rana fmt` (`tests/fmt/`), unchanged syntax trees, idempotence |
| `tests/lsp_test.ml` | `rana lsp` (initialization, diagnostics, hover, go to definition, completion, formatting) |
| `tests/cli_test.ml` | The command line (exit codes, `io.args`, `fmt`, `repl`, `doc`) |
| `tests/random_test.ml` | Compares the random generators with published reference values (xoshiro256\*\*, SplitMix64) |
| `tests/grapheme_test.ml` | Checks grapheme splitting against every case of the official Unicode 18.0 test data `tests/unicode/GraphemeBreakTest.txt` |

## Implementation notes

### Stages of checking a program
The prelude is checked in order as a sequence of bindings. User sources are checked in the following stages.

2. Build the namespace tree. All type definitions are registered before their contents are converted (mutual references between `Sum` types are allowed; alias cycles are errors).
1. If only one file is the target and it starts with a binding (`name :`, `#sum`, etc.), the whole file is read as the contents of the namespace `main` (single-file mode, 0.26 A-3). `#ns` or `#project` in such a source is an error. When a folder is given, or sources are read through `#project`, each source needs `#ns`.
3. Stage A (classification): walk the namespaces from the outside in, expand the name-resolution-stage sugars, and decide for each binding whether it is a declaration, an added implementation or a name definition, using only the written types (type annotations and the types of lambda parameters). Duplicates are errors; hiding a name that has implementations is a warning. A definition directly in a namespace that hides a value or type name of the initial environment is also a warning (0.26 A-4). The names of the core types of the language (`Type` `Num` `Float` `Text` `Bytes` `Array` `Io` `->` `Sum` `Fields`) cannot be defined. Each implementation is checked for being an orphan and registered in the program-wide set (or the set of `m.N` for orphans). Overlaps are errors.
4. Stage C (main check): definitions without annotations are inferred per group of mutually referring definitions (strongly connected components), dependencies first; annotated definitions and implementations are checked. This includes implementation selection and dictionary passing. It is repeated until forward-referenced polymorphic functions and the dictionary arguments of mutually using implementations stop changing (a fixed point).

### Sum types
A type defined with `Sum` is a nominal type and always distinct from function types. Only when a value of a sum type is at the head of a function application is it unfolded one level into the Scott-encoded form `-> r (-> a r) r` (r is a fresh type variable for each unfolding).

- If the type of the head of an application is still unknown, the choice between case analysis and function call is deferred; if it is still undecided at the end of inferring the definition, it becomes a function type.
- Only when comparing with an annotation (`unify_check`) is a function-typed value checked as a sum-typed value, treating the r of the unfolded sum type in the annotation as a rigid type variable.

### Telling declarations from implementations
The result of inferring the body is not used. A type annotation not followed by a definition is a declaration. For a name whose declared type D is known, a definition is an implementation of that type if its annotation is a strict instance of D; if it has no annotation or the annotation equals D, the types of the lambda parameters are matched against the argument types of D (a position that is only `_` is undetermined, `_` inside a type is a fresh type variable, a lower-case name is a named type variable). If all type variables of D are determined and at least one is a concrete type, it is an implementation; otherwise it is a name definition. Without a declaration, if all definitions following an annotation with type variables are implementations, the annotation becomes a declaration. The type variables of an implementation's type are checked as fixed types (rigid type variables) throughout the body.

### Name-resolution-stage sugars
`#case` is expanded into an expression that tries the arms from top to bottom. The value being matched is bound once to an internal name, and if a pattern has a constructor, an annotation of its type (with `_` type arguments) is added. The continuation on failure (the next arm) becomes a lazy binding. A `\` inserted by the expansion is treated as an internal frame, and a user's `%n` refers to the innermost `\` the user wrote. Exhaustiveness and unreachable arms are checked with a pattern matrix (usefulness check), with an example of a missing case. Destructuring in a binding is expanded into one binding per variable that extracts it from the right-hand side when used.

### Polymorphic recursion
Inside the body of a function with a type annotation, the function itself is treated as a name with the annotated type, with fresh type variables at each reference. The required dictionary arguments come from the previous iteration of the stage C fixed point. A function without a type annotation is monomorphically recursive.

### Ordering
`<` `>` `<=` `>=` `min` `max` are ordinary prelude functions that use the names with implementations `partial-compare` and `compare`. `#derive(T <)` creates both implementations; for `compare`, after stage A it checks whether all concrete field types have a `compare` implementation, and removes it if not. `list.sort` is a stable merge sort.

### Implementation selection by type
- A constraint is recorded for each occurrence of a name and resolved at the end of the definition. If the heads of all required types (the types matching the declaration's type variables) are type names or `->`, the implementation is chosen on the spot even if type variables remain, and only the dictionaries for those type variables are taken (context reduction). A constraint where any head is a type variable is turned into a dictionary argument of the top-level definition (dictionary passing). If the required type then unifies with no implementation's type, it is an error. `check` shows these as `;; required implementations:`.
- Implementations belong to names and form one set per program (except orphan implementations).
- Inside the body of an implementation, the same name may be used at any type; a use at the same type is a recursive call to itself. The body of an implementation that takes dictionary arguments is wrapped in `Guard`; re-entering the evaluation of the same implementation with the same dictionaries while it is being evaluated stops with R0004 ("the value requires its own result to be computed") (0.26 B-1; dictionaries are compared by physical identity). The dictionary arguments of mutually using implementations are determined by the stage C fixed point.

### Syntactic sugar
The syntax tree is rewritten after parsing and before type checking. Inserted names (`cons` `nil` `array.of-list` `result.then`, and `=` `show` etc. used by `#derive`) are written as the internal names `#prelude.name`, which users cannot write, and refer to definitions in the initial environment. The names of values in the code generated by `#sum` and `#derive` are also internal names such as `#f1`. Only inside the prelude can internal names of the form `#name` (`#show-field` etc.) be written. The bracketing rule of `show` (0.26 C-4: a field's result is wrapped unless it reads as a single atom) is implemented by `#show-field`. It lexes the result and treats it as one atom if it is one token, a `( ... )` around the whole, or a `#name(...)` spanning the whole, and it parses. The `show` of `Text` escapes `\"` `\\` `\n` `\t` `\r` and writes invisible characters (except space, U+200D, U+FE0F and tag characters) as `\u{...}` (C-3).

### Name lookup
For a name with `.`, `a.b.c`, the first part `a` is looked up as a namespace name from the current namespace outward (up to root), and the rest is followed from the namespace found (`rect.name` inside the same namespace also works). If the rest is not in the namespace found, it is an error; lookup does not fall back to an outer namespace with the same name (such as `num` in the initial environment). If no user namespace `a` exists, the namespaces of the initial environment are searched. `#as` aliases are replaced at the syntax stage with `#root.full-name` (`#prelude.name` for namespaces of the initial environment). A name starting with `_` is an error when referenced from outside its namespace through a name with `.`.

### Namespaces of the initial environment
`num.add` and the like are names inside the initial-environment namespaces `num` `float` `text` `bytes` `array` `list` `maybe` `result` `math` `io` `path` `random` `regex` `debug` `test` `run` `pair` `map` `set`. If root has a user namespace with the same name, it takes precedence with a warning, and the names of the initial-environment namespace with that name (including built-in functions) become invisible to the user program. Names inserted by the prelude and by sugars keep referring to the initial environment.

Rana puts no names of its own that are not in the reference into the initial environment (D56; in 0.21 all names of the initial environment were checked against the reference; names of its own would go into the namespace `rana`). Helper definitions and built-in functions used inside the prelude have internal names starting with `#` (`#list-sum`, `#float.nan`, etc.) and cannot be written in user programs.

### Evaluator (reference "Evaluation")
Lazy evaluation (call-by-need) where arguments are passed as thunks. The evaluator pushes "what to do next" (continuation frames) onto its own array rather than the OCaml stack, and grows it by copying into an array of the next Fibonacci size when it is full. So the depth of non-tail recursion is limited only by available memory, regardless of the OS stack size (8MB etc.). Reaching the limit stops with an out-of-memory error.

- A function application moves into the body without pushing a frame.
- Evaluating a thunk pushes an update frame that stores the value. If the frame on top is already an update frame, the new thunk is made a forwarder to the previous thunk instead of pushing. The evaluation of the arm chosen by `#case`, or by case analysis with a sum-typed value such as `Bool` at the head, is the value of the outer thunk itself, so tail positions are evaluated in constant space without changing the meaning.
- For built-in functions, the evaluator evaluates the strict arguments first and then calls them. `strict a b` evaluates `a` and then evaluates `b` in tail position.
- `list.sum` and `list.product` are names with implementations, for `Num`, `Float` and `Text` (`sum` only) (0.26 C-8).
- When evaluation fails, the thunks being evaluated are restored (so that in test execution a failed test does not affect later tests).

### Input and output
A value of `Io a` is a description made of `io.pure`, `io.then`, `io.all` and `IoAct`, which holds an action (a name and the function to run). `io.println` and the like only return an `IoAct` and do nothing. When `main.main` has type `Io`, `src/io_exec.ml` interprets the value from the front and executes it while pushing the continuations onto a list (repeated `io.then` also uses constant space). New kinds of actions (calls to external functions, etc.) can be added just by adding built-in functions that return an `IoAct`, without changing the interpreter.

### wasm extensions (reference "Extensions")
`#extern(name (type) "file" "function")` is expanded at the syntax stage into a definition with the internal name `#extern:number`; at the type-checking stage the following is checked before it becomes a value of the same form as a built-in function.

- The type is a concrete function type whose arguments and result are only `Num` `Bytes` `Float` `Text` and `#sum` types (recursive types are represented by making the value-passing type cyclic). `Io` is allowed only as the outermost result.
- The module is loaded with wasmtime, and it is checked that the value-passing version (the result of `ranuncula_abi_version : () -> i32`) is 2 (D55; version 2 since 0.23), that the only imports are WASI 0.1 (`wasi_snapshot_preview1`), that the result is `Io` if there are imports, and that the function and `alloc` are exported. The version is read from an instance created just for that purpose (`_initialize` is not called; imports are filled with functions that trap when called). A module that does not export it, or that returns anything other than 2 (including version 1 up to 0.22), is a load-time error (exit code 2). The standard extension `stdext/regex.wasm` and the test extensions (`tests/ext`) export this function too. There is no library for extension authors yet (an extension writes `#[no_mangle] pub extern "C" fn ranuncula_abi_version() -> i32 { 2 }` itself).

Value-passing format (version 2; all numbers little-endian; reference "Value passing format"):

| Type | Format |
|---|---|
| `Num` | 1 sign byte (0 for zero or positive, 1 for negative), the byte count of the numerator's absolute value (u32), the bytes of the numerator's absolute value (least significant first), the byte count of the denominator (u32), the bytes of the denominator (least significant first). Reduced, with denominator 1 or more. For integers the denominator is `01 00 00 00 01` (length 1, value 1) |
| `Bytes` | The byte count (u32) and the bytes as they are |
| `Float` | 8 bytes of IEEE 754 double precision |
| `Text` | The byte count (u32) and the UTF-8 bytes |
| `#sum` types | The constructor index (u32) and the values of each field |

If the denominator of a `Num` received from a module is 0, Rana treats it as a result that does not fit the type (a runtime failure); if it is not reduced, Rana reduces it.

Migrating from version 1 (up to 0.22): a function returning `Num` (formerly `Int`) appends the denominator after the numerator, and `ranuncula_abi_version` returns 2. A function receiving `Num` reads the denominator after the numerator (even a function that accepts only integers should check that the denominator is 1).

A non-function `Io a` type (example: `(Io Num)`) can also be declared; when that `Io` is executed, the function is called with an empty byte sequence as its argument.

Values are written and read with an own stack, so even long lists do not use the OCaml stack. A function declared without `Io` gets a fresh instance on every call if the module has no imports. Functions declared with `Io`, and functions of modules with imports, keep using one instance per file for the whole run (0.26 C-2; separate from the instances created for functions without `Io`). If the module exports `dealloc : (i32, i32) -> ()`, it is called with the locations of the argument and the result after the result is read (D-3). If the module exports `_initialize`, it is called once when an instance is created (for modules without imports, on every re-creation; N37). Traps and results that do not fit the type are runtime failures. WASI `proc_exit` exits with the exit code as `io.exit` does (wasmtime's `proc_exit` traps for 126 and above, so Rana replaces it).

### Num (exact rationals; reference "Arithmetic rules", D61)
A `Num` value has two forms. A number with denominator 1 is `VInt` (zarith's `Z.t`); others are `VRat` (numerator and denominator from `src/rat.ml`, reduced, denominator 2 or more). `Runtime.num_v` chooses the form of a result by its denominator, so the same number always has the same form.

- Fast path for integers: built-in functions such as `+` `-` `*` `num.quot` `mod` and comparisons compute with `Z` when both sides are `VInt`, without rational arithmetic. `/` returns `VInt` when integers divide exactly.
- Position arguments (`list.get`, `text.get`, `array.get`, `array.set`, `text.slice`, `bytes.get`, `bytes.slice`) are out of range (`none`) for a `VRat`. Count arguments (`list.take` etc.) are truncated toward 0 (`list.take` and the like go through the internal name `#num.trunc` in the prelude).
- The exponent of `^` is also truncated toward 0. A non-integer number literal as the exponent is a warning (when `^` refers to the initial environment's). A power whose exponent's absolute value exceeds 2^40 is an out-of-memory error.
- `num.to-float` computes, as an integer, a quotient of more than 64 bits from the numerator and denominator, uses the remainder as the lowest (sticky) bit, and then rounds to `Float`, giving the nearest value (ties to even). If the result is in the subnormal range (absolute value below 2^-1022), it rounds directly to a multiple of 2^-1074 to avoid double rounding. `float.to-num` is the exact value of the `Float`.
- `show` gives an exact decimal if the denominator's prime factors are only 2 and 5, and a fraction otherwise.
- `num.div` is exact division (the same as `/`), and `num.quot` is the quotient of Euclidean division (0.26 B-8).
- `text.to-num` gives `err (out-of-range)` for numbers whose exponent's absolute value exceeds 1,000,000 (A-8; an implementation limit allowed by the reference).

zarith's `Q` is not used because of linking the browser version (to keep the combination with the bundled `zarith_stubs_js` small). `wasm_z_cdiv` and `wasm_z_fdiv` in the bundled `zarith_stubs_js` required functions that do not exist in JS, and using `Z.cdiv` (used by `math.ceil`) failed to link, so they were rewritten with BigInt only (`browser/vendor/zarith_stubs_js/README.md`).

Speed of 0.22 (`Int`) and 0.23 (`Num`) (native, 1,000,000 elements; the minimum time of 5 alternating runs each):

| Operation | 0.22 | 0.23 |
|---|---|---|
| `list.sum (list.range 1 1000000)` | 1.47 s | 1.25 s |
| `list.fold (\ _ _ , + %1 %2) 0 ...` | 0.85 s | 0.75 s |
| `list.sort` (1,000,000 elements) | 6.16 s | 6.52 s |
| `fib 25` (recursive) | 0.33 s | 0.26 s |
| A loop of 3,000,000 iterations | 7.04 s | 7.01 s |
| Sum of 1,000,000 `/ k 100` (0.23 exact `Num`, 0.22 `Float`) | 1.45 s (`Float`) | 1.93 s (`Num`), 1.52 s (`Float`) |
| Exact sum from 1/1 to 1/3000 (fractions with growing denominators) | — | 0.07 s |

### Bytes and debug.trace (D64, D62)
`Bytes` is a built-in type whose values are OCaml strings (`VBytes`). `#bytes(...)` is expanded at the syntax stage into `bytes.of-list #list(...)` after checking that the elements are integer literals from 0 to 255. It has implementations of `=`, `show`, `partial-compare` and `compare` (lexicographic) (`partial-compare` is N73 of 0.24). `debug.trace msg x`, when evaluated, writes `msg` and a line break to standard error (in the browser version, an event with stream `"err"`) and evaluates `x` in tail position.

### Regular expressions
`Regex` is a built-in type whose contents are a validated pattern string. `regex.*` calls the functions of the standard extension `stdext/regex.wasm` embedded in Rana, with the same value-passing format as `#extern`. `#re("...")` calls `compile` of the standard extension at the syntax stage to validate it. The agreement with the standard extension (the module function names `compile` `matches` (for `regex.matches?`) `find` `find_all` `groups` `named_groups` `replace` `split`; `Regex` is the pattern's `Text`; `compile` returns `Result Unit Text`) is as in the reference section "Regular expressions". `named_groups` returns a list of pairs in name order, and Rana turns it into `Map Text Text` (D43).

### Map and Set (reference "Map", "Set")
`Map` and `Set` are built-in types whose contents are weight-balanced trees written in OCaml (Adams' method, delta 3, ratio 2; `src/coll.ml`). Nodes store their size, so `map.size` and `set.size` take constant time. The internal form is not visible to user programs. For functions that compare keys (`map.insert` etc.), the wrapping prelude function passes the `compare` implementation to the built-in function (`#map.insert` etc.), which calls it through the evaluator (N47: functions that do not compare do not require `compare`). If the `compare` implementation directly calls a built-in function (`Num`, `Text`, `Bytes`), it is called without going through the evaluator. Keys and elements are evaluated to weak head normal form when inserted into the tree (N48); values are kept lazy. The values of `map.map` are lazy. `map.fold` and `set.fold` evaluate the intermediate value to weak head normal form at each step (N53). `#map` and `#set` are expanded at the syntax stage into `map.from-list` and `set.from-list`, and literal keys and elements with the same value (numbers compared by value, strings by their unescaped contents) are errors.

In 0.19.0 they were written in Ranuncula in the prelude, but 100,000 insertions took 19 seconds, so they were made built-in (about 1.5 seconds for the same work).

### list.*, text.*, array.* (D46)
- `list.*`: frequently used functions (`list.range` `length` `map` `filter` `reverse` `fold` `sort-by`, and the bodies of `unique` `maximum` `minimum`) are built-in functions (`src/coll.ml`); the rest is Ranuncula in the prelude. All functions that return a new list build it lazily (built-in functions too make the rest of the list "an unevaluated thunk calling the same built-in function"). So they combine with the infinite lists of `list.iterate`. Functions that look at all elements loop in OCaml, or in tail calls that evaluate the intermediate value with `strict`, so they do not use stack in proportion to the length. `list.fold` (and `array.fold`, which uses it) evaluates the result of `f` to weak head normal form at each step (N53; the initial value is not evaluated if `f` does not use it). `list.fold-right` keeps intermediate values lazy. The string-searching functions of `text.*` (`starts-with?` `ends-with?` `contains?` `index-of` `replace` `split`) search for matches as bytes and count only those whose both ends are at grapheme boundaries of the target (N51). `list.sort-by` is a stable sort.
- The empty-list values of `list.sum` and `list.product` are chosen by internal names with implementations (`#list.sum-unit` `#list.product-unit`) that only the types implementing the prelude's `+` and `*` (`Num` `Float` `Text`) have.
- `text.*`: all built-in functions (`src/textfns.ml`). Positions and lengths are counted in graphemes. `text.upper` and `text.lower` use the Unicode 18.0 Simple_Case_Mapping table (generated by `tools/gen_unicode.py`).
- `array.*`: in the prelude, by converting to a list and computing with `list.*` (`array.length` and `array.get` are built-in).

### display and #fmt
`display` has implementations that return `Text` unchanged and, for the other prelude types, the same string as `show`. `#derive(T display)` creates the implementation `\ T , show %1`. `#fmt("...")` re-reads the string literal in the source at the syntax stage (`{` and `}` are judged by the source characters; `\u{7B}` is an ordinary character) and expands into an expression chaining `text.concat` from the left. Errors are reported at the position inside the string.

### Large inputs
Lexing, parsing, sugar expansion and type checking do not use stack in proportion to the size of the input. OCaml's `List.map`, `@` and the like are replaced with tail-recursive versions (`src/tailrec/`), and the sets of names in the checker are looked up in hash tables. A `#list` with many elements is split into groups of 64 and concatenated. The nesting depth of expressions (brackets, long `#pipe`, etc.) has a limit; on overflow it becomes the error E0601 ("implementation limit: the expression is nested too deeply to check") (native converts `Stack_overflow`, the browser converts RangeError). The tests are `tests/large_test.ml` and `browser/test/large.mjs` (100,000 lines etc.).

### Lexical rules (reference "Comments", "Number literals")
Outside strings, from `;` to the end of the line is a comment (D60; including a `;` in the middle of a line or of a token; there is no distinction by the number of `;`, and there are no range comments). A comment separates the tokens before and after it, so `;` cannot be used in identifiers. tokenize returns comments starting with `;;;` as doc-comment and others as comment (the comments `rana doc` picks up; a tool convention that does not affect the reference's meaning). A token where a digit directly follows `-` or `~` is a negative number literal (D45). For a token starting with a digit (or a digit after `-` `~`), the rules for number literals take precedence over the rules for invisible characters and emoji components (N46). A single BOM (U+FEFF) at the start of the source is skipped, and positions are counted including the BOM (N45). If `#!` follows, the rest of that line is a comment (D50; comment in tokenize). Invisible characters in identifiers (Cc, Cf, Zs, Zl, Zp and Default_Ignorable_Code_Point, except ZWJ in emoji sequences, U+FE0F and tag sequences) are errors that show the code point (D39). Number literals are read by `src/numlit.ml`. Everything without the suffix `f` is `Num` (exact): `0.1` is 1/10, `1e3` is 1000, `1/3` is a fraction (D61; a fraction with denominator 0 is a syntax error; the exponent of a `Num` in exponent notation is limited to an absolute value of 1000000, and larger ones are implementation-limit errors). Those with `f` (`0.1f`) are `Float`, rounded to the nearest value with strtod (infinity if out of range, 0 if too small). A trailing `f` in a hexadecimal number is a digit (`0x1f` is 31). The `show` of a `Num` is an integer, an exact decimal (`1.5`) or a fraction (`1/3`). The `show` of a `Float` is the shortest digits that round-trip plus `f`, in exponent notation (`1.0e21f`, `-1.5e-8f`) when the absolute value is `1e21` or more or below `1e-7`. `float.to-text` and the `display` of `Float` do not add `f`. `show`, `num.to-text` and `float.to-text` print negative numbers as `-3`, `-1.5` (D48). Negative infinity is `(~ inf)` in `show` and `"-inf"` in `float.to-text`.

### Random numbers
`Seed` is a built-in type whose contents are the xoshiro256\*\* state (four 64-bit values). `random.seed-of n` feeds `n mod 2^64` to SplitMix64 to make the state. `random.int` follows the reference's procedure (take `k` 64-bit values, the first as the most significant, and retry if the result is at or above the largest multiple of `n` not exceeding `2^(64k)`). `io.seed` uses 32 bytes of `/dev/urandom` as the state.

### Strings
Lengths and positions are counted in grapheme clusters (UAX #29, Unicode 18.0). The property tables were generated by `tools/gen_unicode.py` from the data of the npm package `@unicode/unicode-18.0.0` (the package's code is not executed; only the encoded ranges are read). All of the official Unicode 18.0 test data (`tests/unicode/GraphemeBreakTest.txt`, 853 cases) passes.

## Items the reference leaves to Rana

| Item | Rana |
|---|---|
| Sources to load | As in the reference section "Sources to load". `-e` as an extension. When a file is given, only that file is read, and a `#project` in it is ignored with a warning (N56). A `#project` in a `-e` source is also ignored with a warning |
| Display of values without `show` | Functions are `<function>`, sum types the full name of the constructor, list-shaped types `[1 2]` |
| Memory limit | Default is half of physical memory (4GB if unknown). Changed with `--max-memory` or `RANA_MAX_MEMORY` |
| Specifying the target file (D49) | The `FILE` of `rana run FILE`. The project folder is the folder containing `FILE`; for `-e`, the current folder |
| WASI imports | wasmtime-wasi preview1. Standard input and output are inherited, and the current directory is opened as `.`. Arguments and environment variables are the same as those visible through `io.args` and `io.env` (argv[0] is the module path written in `#extern`; environment variables that are invalid UTF-8 are not passed; N41) |
| How the state of a module declared without `Io` is reset | A fresh instance on every call. Results are not cached |
| Which arguments go to the program (D49) | Everything after the file (or `-e SOURCE`, `--`) |
| How `io.run` finds programs | Searches `PATH` (as `execvp` does). The exit code of a program ended by a signal is 128 + the OS signal number (0.26 D-2) |
| `io-error` description | The path and the OS error description |
| `io.glob` | `*` also matches a leading `.`. `**` does not descend into symbolic-link folders. A pattern without `*` gives a single result if the path exists |
| Origin of `io.monotonic` | The origin of the OS `CLOCK_MONOTONIC` |
| Seed of `io.seed` | 32 bytes of `/dev/urandom` (the time if it cannot be read) |
| Depth limit of implementation search | 64 |
| Showing and suppressing warnings | Written to standard error. No way to suppress them yet |
| Failure reason of `test.eq` | `description: actual X, expected Y` (`X` and `Y` are `show` results) |
| Test command | `rana test`. Results are `ok   full-name` / `FAIL full-name: reason`, followed by `;; tests: N, passed: M` |

## Questions to the reference

Things the reference does not say, or that can be read two ways, and places where Rana and the reference disagree, are reported to the reference side as "questions to the reference" with a reproducing program (numbered from N84 since 0.1; earlier ones were "questions to the reference" of the Draft period). Those with a decision are added as tests to `tests/cases/` (`qNN_*`, `nNN_*`, `v07_*`, `v08_*`, `v09_*`, `v11_*`, `v12_*`, `v13_*`, `v14_*`-`v26_*`, etc.). The command-line tests (exit codes, exit codes of `rana test`, ignoring `#project`, `io.args`, the project folder, running a file with a `#!` line directly) are in `tests/cli_test.ml`.

Writing tests:
- A single file, or a directory (loaded as a project folder; the expected result is written in `main.rncl`)
- Directive lines start with `;; ` (or `;;; `)
- `;; expect: value` (the printed value) or `;; error: code` (of the form `E0447`; an error with that code) on the first line. If it is not of the form of a code, the error text is checked for containing the string. A test that needs code on line 1 may put it on line 2 or later
- `;; warning: code` (that warning is reported; compared by text if not of the form of a code), `;; no-warning` (no warnings)
- `;; stdin-noeol` (no line break at the end of standard input)
- `;; mode: test` and a sequence of `;; out: line` (the output of the test command)
- A sequence of `;; out: line` is also used for standard output when `main.main` is `Io`. A sequence of `;; stdin: line` becomes standard input, and when it ends with `io.exit` a final line `[exit N]` is added

## Out of scope or not supported

- What the reference puts out of scope (types as values, calendars and time zones, etc.)
- A persistent vector for `Array` (currently updates copy the array in O(n); the meaning follows the reference)

## Built-in functions (private API)

As in the reference section "List of built-in functions". The target of the operation (a string or an array) is the last argument.

- Numbers (exact rationals; D61): `num.add sub mul div mod pow neg eq? lt? gt? le? ge? to-text to-float to-fixed checked-div checked-mod integer? numerator denominator` (`/` is the internal name `#num.divide`)
- Floating-point numbers: `float.add sub mul div mod pow neg eq? lt? gt? le? ge? to-text to-num total-compare to-fixed` (`nan` and `inf` are prelude names; D52 removed `float.nan` and `float.inf`)
- Math functions: `math.pow`. `math.abs floor ceil round round-away sqrt exp log sin cos tan` are prelude names with implementations for `Num` and `Float` (the `Float` computation uses the internal names `#math.*`)
- Random numbers: `random.seed-of int float`
- Input and output: `io.print println eprint read-line read-all read-all-bytes read-file write-file read-bytes write-bytes remove-file make-dir args exit run now monotonic seed env list-dir exists? file? dir? real-path current-dir glob pure then all`
- Paths (D51): `path.join join-all split parent name stem extension with-name with-stem with-extension absolute? normalize relative-to under?` (`src/pathfns.ml`; computed on strings only, without looking at the file system)
- Strings: `text.concat length eq? lt? gt? le? ge? get slice code-points to-num join split lines words chars trim trim-start trim-end upper lower starts-with? ends-with? contains? index-of replace repeat reverse pad-start pad-end empty?`
- Bytes (D64): `bytes.length get slice concat of-list to-list of-text to-text to-hex of-hex` (`=`, `show` and `compare` are the internal names `#bytes.*`)
- Debugging (D62): `debug.trace`
- Arrays: `array.empty push get set length of-list to-list` (the other `array.*` are in the prelude)
- Lists: `list.range length map filter reverse fold sort-by` (the other `list.*` are in the prelude)
- Map and Set: `map.empty singleton size to-list keys values map filter fold`, `set.empty singleton size to-list fold`; comparing functions are the internal names `#map.*` `#set.*` (the prelude passes `compare`)
