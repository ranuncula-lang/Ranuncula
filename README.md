# Ranuncula

> **This repository is archived.** It holds the OCaml implementation of Rana up to 0.11.1.
> Rana is developed at [ranuncula-lang/Rana](https://github.com/ranuncula-lang/Rana) from 0.12.0.

Ranuncula is a programming language. Rana is the name of its implementation and tools (this repository), and is also used as a short name for the language. The command is `rana` and source files use the extension `.rncl`.

This is version 0.11.1 (Ranuncula 0.11 Beta). The language is defined by one document; the older ones are kept as records:

- [docs/reference.typ](docs/reference.typ): the Ranuncula 0.11 reference, a full description of the language (not a list of changes). 0.11.1 adds to it what 0.11.0 left unsaid: constructors of the prelude are written by `inspect` in the positional form even with named fields (`Pair 1 "a"`, `Run 0 "" ""`; N138), the implementations of `Error`, `Run` and `Test` (N139), the section "Fail and Eff" (N140), and that `rana check` lists names in the order of their declarations. 0.11 lets the left side of an implementation be a full name, `Geo.area @Hex: ...`, so a type can implement a name declared in another namespace (A71; aliases are expanded, a private name or a value that is not declared with holes is an error, and the orphan rule is the same as for short names). It also reviews the standard library (A68): six common names are added (`flatten`, `collect`, `get-or`, `empty?`, `reverse`, `cat`), the functions of namespaces that did the same are removed, some names are renamed (`has?` to `contains?`, `Map.has?` to `Map.contains-key?`, `map-index` to `map-with-index`, `Map.to-list` to `Map.to-pairs`, `Bytes.to-list` to `Bytes.to-nums`, `Pair.fst` and `Pair.snd` to the fields `Pair.first` and `Pair.second`), `+` adds only numbers (texts are joined with `cat`), `inf` and `nan` move to `Float.inf` and `Float.nan`, and random numbers become the effect `Random` (`Random.with-seed`, `Random.with-io`). A removed or renamed name is the error E0562, which names what to write instead. `inspect` writes constructors with their full names from the root (`Geo.Rect 2 3`), except those of the prelude. The 0.10 specification is kept in [docs/draft/ranuncula-0.10-spec.typ](docs/draft/ranuncula-0.10-spec.typ). 0.10 removed `>>` (write `|>` or a lambda; E0127), added the common names `filter`, `length` and `to-list` in place of the functions of namespaces that did the same (A59), strict fields marked with `!` (A62), and declarations with two or more kinds of holes (A58). The 0.9 specification is kept in [docs/draft/ranuncula-0.9-spec.typ](docs/draft/ranuncula-0.9-spec.typ). 0.9 added types that gather what values can do, `(has name...)` (A61): a value of `List (has inspect)` can be of any type that has `inspect`, and different failure types can be gathered as `Result (has display) a` or `Fail (has display)`. `project { }` gets the item `libs`, a list of folders whose files are read as libraries (A60). The 0.8 specification is kept in [docs/draft/ranuncula-0.8-spec.typ](docs/draft/ranuncula-0.8-spec.typ). 0.8 kept the syntax of 0.7 and answered the questions N117-N122: an alias named after a core type (`Io: List,`) is the error E0508 like a namespace (N117); `--max-memory none` lifts the limit, and an invalid `RANA_MAX_MEMORY` is the error E0802 (N118); `inspect` writes the control characters C0 and C1 as `\u{...}` (N119); the hint of S4 is a note of the original error, which keeps its code, and E0509 is retired (N121); a lone CR in a string is an error (N122). The 0.7 specification is kept in [docs/draft/ranuncula-0.7-spec.typ](docs/draft/ranuncula-0.7-spec.typ). 0.7 kept the syntax of 0.6. A CRLF line break inside a string literal is a line feed in the value (S1); the REPL continues an input only while a bracket, a string or `\(` is open, and `-e` and REPL inputs are parsed on their own (S2); a core type name (such as `Num`, `Text`, `Io`) cannot name a namespace (S3, E0508); a binding read as a type annotation because its right side starts with a type name gets a hint to add parentheses when that reading would succeed (S4); control characters in diagnostics and test reports are escaped (S5); `--max-memory` has a strict format and the limit also covers large single allocations (S6); `Test.run-io` decides by the operation itself; E0615 shows the other file as a related position (N115). The 0.6 specification is kept in [docs/draft/ranuncula-0.6-spec.typ](docs/draft/ranuncula-0.6-spec.typ). 0.6 kept the syntax of 0.5 and added `strict-deep` (N108); a namespace bound directly in a file is a top-level namespace and only value bindings go into `Main` (N105); `rana test -e` runs the tests of its input (N106). The 0.5 specification is kept in [docs/draft/ranuncula-0.5-spec.typ](docs/draft/ranuncula-0.5-spec.typ). The syntax that 0.5 introduced: (every item of a block ends with `,` and line breaks and indentation have no meaning, namespaces bound with `Name: { }`, `|` before every constructor, effect rows separated by spaces, interpolation `\(expr)`, `inspect`, lambdas `\x. body`, effects with `effect`, `handle` and `resume`, `project { }`, the standard library names). The 0.4 specification is kept as a record in [docs/draft/ranuncula-0.4-spec.typ](docs/draft/ranuncula-0.4-spec.typ) (the 0.2 specification is in [docs/draft/ranuncula-0.2-syntax.typ](docs/draft/ranuncula-0.2-syntax.typ); there is no 0.3).
- [docs/draft/ranuncula-0.1-reference.typ](docs/draft/ranuncula-0.1-reference.typ): the Ranuncula 0.1 reference, which the specifications up to 0.10 were read together with. The 0.11 reference replaces both.

To learn the language, start with [docs/tutorial.md](docs/tutorial.md): small complete programs from the first `main` to effects, tests and error messages.

0.5 through 0.11 do not read the 0.4 syntax (items separated by layout, `ns`, `show`, interpolation with `{ }`), and there is no conversion tool. `rana fmt` does not add a missing `,`; the language server offers a quickfix that inserts it.

```
project { entry: Main.main, },

fact: Num -> Num,
fact: \n. case n
  | 0 -> 1
  | n -> * n (fact (- n 1)),

read-number: do {
  line <- Io.read-line,
  s <- Fail.from-maybe (IoError "no input") line,
  n <- Text.to-num s,
  pure n,
},

main: do {
  n <- Fail.catch (\e. 0) read-number,
  Io.println "fact \(n) = \(fact n)",
},
```

`read-number` is inferred as `Eff {Io (Fail Error)} Num`: it reads input (`Io`) and can fail (`Fail Error`); `<-` on the `Result` of `Text.to-num` raises `Fail` on `Err`. `Fail.catch` handles the failure, so `main` has only `Io` left.

## Versions

Ranuncula and Rana share one version, `0.n.x` until 1.0. `n` goes up with a release that changes the language, and `x` goes back to 0. `x` goes up with a release that fixes only Rana and leaves the language unchanged. `rana --version` prints both, as in `rana 0.11.1 (Ranuncula 0.11 Beta)`. The `spec` item of `project { }` (`spec: 0.11`) is compared with the first two numbers of the running Rana's version, and a different value gives the warning W0010. Releases are tagged `v0.1.0`, `v0.2.0`, `v0.4.0`, `v0.5.0`, `v0.6.0`, `v0.6.1`, `v0.7.0`, `v0.8.0`, `v0.8.1`, `v0.9.0`, `v0.9.1`, `v0.10.0`, `v0.11.0`, `v0.11.1` and so on (there is no 0.3); a `v*` tag runs the release workflow.

Before 0.1 (Beta), the language specification and Rana had separate documents and versions; that period is called Draft. The Draft-period specifications are kept in [docs/draft/](docs/draft/), and the Draft-period Rana tags are renamed with the prefix `draft/`. In this README, `Dnn`, `Nnn` and `A-n` are the numbers of design decisions and questions, counted through all periods; `Ann` (such as A14-5) refers to the decisions cited in the specifications.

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

```bash
cd examples/sample && dune exec rana
```

```bash
dune exec rana -- test examples/tests.rncl
```

```bash
dune exec rana -- -e '[1 ..= 3] |> map (\x. * x x) |> fold + 0'
```

```bash
dune test
```

### Sources to load (A14-4, A14-5, N92)

- `rana` with a folder (or no argument, for the current folder) reads every `.rncl` file directly in that folder. Subfolders and files whose names start with `_` are not read. File names and locations have no meaning in the program, and the same namespace written in two files is an error.
- Directly in a file, namespaces (`Name: { ... },`), `project { },` and bindings may appear. A namespace bound directly in a file is a top-level namespace (`Geo: { },` is `Geo`, not `Main.Geo`; N105). Value bindings outside a namespace are the contents of the namespace `Main`. Only one file of a program may have them; two such files are the error E0615, at the second file, with the first binding outside a namespace of the other file as its related position (N115). Such bindings together with an explicit `Main: { },` (in the same file or another) bind `Main` twice: the error E0616, at the explicit `Main`; the first binding outside a namespace is shown as its related position (a `note:` line, `relatedInformation` in the LSP server and `related` in the browser version; N113).
- `rana FILE` reads only that file.
- `project { }` appears at most once in the whole program. Its items are `entry` (a full name such as `Main.main`), `spec` (a version written without quotes, `0.11` or `0.11.1`; the numbers are compared as numbers, so `0.10` is not `0.1`) and `libs` (A60).
- `libs: ["../geo-lib" "vendor/json"]` lists more folders to read. Paths start from the folder of the file with `project { }` (the folder of the program, or of the file given to `rana FILE`; `libs` is read in both cases). The `.rncl` files directly in each folder are read (not subfolders, not files starting with `_`). A library file can only bind namespaces directly inside it: `project { }` or a binding of `Main` there is the error E0620, and a namespace alias such as `G: Geo,` (a binding of `Main`) is E0623, which suggests writing it inside a namespace of the library. The namespaces of a library are top-level namespaces; one also bound by the program is E0621, one bound by two libraries E0622. The `libs` of a library are not followed (a library has no `project { }`): the program lists every library it uses. A folder that does not exist is E0618, a folder written twice E0619 (folders are compared by their real paths, so `../json`, `./../json/` and a symbolic link to it are the same folder), and a value that is not a list of strings E0617 (or E0287). `rana check` prints the types of the library names too, `rana doc` documents the library files after the program's own files, and the LSP server checks the files of `libs` with the program (their errors are reported in their own files; hover and go to definition reach them).

### The entry (A14-5, A20-1, A43-13, N102)

- `rana run` (and `rana` without a command) needs `entry` in `project { }`. Without it, the error E0457 is reported and nothing runs.
- If the entry has type `Eff {Io} a` (`Io a`), the input and output are executed and `a` is dropped. An effect other than `Io` left at the entry is a check-stage error (E0540). If the entry is not `Eff` but has `inspect`, it is evaluated and printed in the `inspect` form. If its type is decided but has no `inspect` (a function, for example), it is the check-stage error E0545; if its type is not decided, E0460.
- `rana check`, `rana test`, `rana repl`, `rana doc` and `rana fmt` do not need an entry.

### Commands

- `rana [run] [FOLDER]`: loads the sources (above), evaluates the entry and prints it, or executes it if it is `Io`.
- `rana [run] FILE [ARG...]`: loads only the given file. The project folder (the base of `extern` paths) is the folder that contains the file.
- `rana [run|check|test] -e SOURCE [ARG...]`: the same as one input of the REPL for every subcommand (N92, N101): an expression is evaluated and printed in the `inspect` form (executed if it is `Eff {Io}`), and bindings are defined (`;; x y`). No entry is needed. With `rana test -e`, the `Test` bindings defined in the input are run and reported as by `rana test`, with the same exit codes (N106). Expressions in the input are not evaluated: each gives the warning W0016. An input without `Test` bindings reports `;; tests: 0, passed: 0` and exits with 0 (N111). The project folder is the current folder. To check or test a source as a file, pass the file.
- `rana [run] -- ARG...`: passes arguments to the program without giving a file.
- `rana [run] --max-memory SIZE ...`: memory limit (`512M`, `2G`, etc.). SIZE is a positive decimal integer, optionally followed by `K`, `M` or `G` (uppercase), and at least 1K, or `none` for no limit (N118); anything else (a value below 1K, `0`, a sign, a value that overflows, hexadecimal, lowercase units, spaces) is the error E0802 (S6). Can also be set with the environment variable `RANA_MAX_MEMORY`, in the same form; an invalid value there is also E0802 (it is not ignored). `RANA_MAX_MEMORY` is read only where the limit applies, the subcommands that evaluate: `run`, `test`, `repl` and `-e` with every subcommand (N123). `rana check` of files does not evaluate and uses no limit, so it ignores `RANA_MAX_MEMORY`, as `fmt`, `lsp` and `doc` do. When `--max-memory` is given, `RANA_MAX_MEMORY` is not read at all (N124). The default is half of physical memory. The limit also applies to large single allocations: `Text.repeat` and powers estimate the size of their result first and fail with R0001 when it is over the limit. A power too large for the number library (`^ 2 (^ 2 40)`) is also R0001.
- `rana check ...`: does not execute; prints the types of the definitions with their full names in the form `Name: Type` (`Main.fact: Num -> Num`), including implementations.
- `rana test ...`: evaluates the definitions of type `Test` in all namespaces and prints the results with full names.

Options for rana itself go before the file (or `-e SOURCE`, `--`). Everything after the file, including words starting with `-`, is passed unchanged to the program, which receives them through `Io.args`.

```bash
rana run --max-memory 1G tool.rncl input.txt --verbose
```

In this example `Io.args` is `["input.txt" "--verbose"]`. A `#!` line at the start of a source is skipped, so a file starting with `#!/usr/bin/env -S rana run` can be run directly once it is executable.

Errors and warnings go to standard error in the form `file:line:col: kind [code]: text` (example: `main.rncl:3:8: type error [E0447]: the name \`nothing\` is not defined`).

**Diagnostic codes**: every diagnostic and every runtime failure has a code. `E` is a check error (exit code 2), `W` a warning, `R` a runtime failure (exit code 3); the 4 digits are a serial number per category (`E01xx` and `E02xx` lexical and syntax, `E03xx` lowering, `E04xx`-`E05xx` types, names, implementations and patterns, `E06xx` loading, `E07xx` extension modules, `E08xx` command line, `E0999` and `R0999` internal errors; N107). When a range is full, new codes of that category take an unused hundred. A code never changes meaning once assigned; codes no longer used are kept as retired and are never given to another message. Codes whose meaning changed were given new numbers, and their old numbers are retired (for example, the syntax errors of 0.1, E0201-E0236, are now E0262-E0297; in 0.4 the self-reference errors E0421 and E0429 became E0530 and E0531, and E0612 became E0615). All text Rana prints is English. The list (code, text, category) is [docs/errors.md](docs/errors.md). The table of codes and texts is `src/msg/messages.tsv`; `python3 tools/gen_messages.py` generates `docs/errors.md`, checks that the `Msg.p "code" "text"` calls in the sources match the table, and that string literals in the sources contain no non-ASCII characters.

**Exit codes**

- 0: finished normally.
- 1: the `n` of `Io.exit n` was outside 0-255. A test failed in `rana test`.
- 2: not executed because of a check-stage error (syntax error, type error, non-exhaustive `case`, no entry, unreadable extension module, etc.). Command-line errors and unreadable source files also give 2.
- 3: stopped by a runtime failure (out of memory, a value that needs its own result, a trap inside an extension, etc.). In `rana test`, a runtime failure during the evaluation of a test: that test fails, the other tests are still evaluated and reported (N99), and 3 takes precedence over test failures.
- `n`: `Io.exit n` (0-255).

## Tools

### rana fmt

```bash
rana fmt main.rncl lib.rncl
```

```bash
rana fmt --check *.rncl
```

- `rana fmt FILE...`: formats the files in place.
- `rana fmt`: formats standard input to standard output.
- `--check`: does not rewrite. Prints the names of files that need formatting and exits with 1 (0 if none, 2 on a syntax error).

Rules (`src/fmt.ml`):
- The tokens and the line breaks of the source are kept. No line breaks are added and long lines are not wrapped. At most one blank line is kept.
- A missing `,` is never added: a source without the `,` that ends an item is a syntax error (E0119) and is not formatted.
- One space between tokens. No space after an opening bracket, and none before a closing bracket, `,`, `:` or the `.` that ends the parameters of a lambda. One space after `,`, `:` and that `.` (`\x. body`). No space after `\` and `@`, and after `..` only when the source had one (`\x`, `inspect@Point`, `..rest`). The `{ }` of a block has one space inside (`{ a: 1, + a 1, }`); the `{ }` of an effect row has none (`Eff {Io (Fail Error)} a`).
- Indentation is only for the eye (A48) and is 2 per level. Inside a block (the file, a namespace, `{ }`, `do { }`, `project { }`, `effect { }`), a line that starts an item is indented 2 more than the line with the `{` (0 directly in the file), and a line that continues an item 2 more than that. Inside `( )` and an effect row, a line is indented 2 more than the line with the opening bracket. Inside `[ ]` and `%{ }`, when the first element is on the line of the opening bracket, the following lines align with it. A closing bracket at the start of a line aligns with the line that opened it.
- A comment line takes the indentation of the next code line. All comments are kept, as are strings (also multi-line ones, and their `\( )` interpolations), a leading BOM and a `#!` line.
- Column widths are counted per grapheme cluster; a cluster containing a character whose East_Asian_Width is W or F counts as 2.
- The syntax tree does not change. `tests/fmt_test.ml` checks, for all test sources, examples, the prelude and the code examples of the reference (`docs/reference.typ`), that the syntax tree does not change and that formatting twice gives the same result.
- Line endings become LF. Tabs become spaces.

From an editor (such as Helix's `formatter`), call it without a file name. A source with a syntax error is not formatted: nothing is written to standard output and the exit code is 2.

### rana lsp

```bash
rana lsp
```

An LSP (Language Server Protocol) server over standard input and output. JSON-RPC and JSON reading and writing are implemented in the repository (`bin/lsp.ml`, `bin/json.ml`).

- Diagnostics (`textDocument/publishDiagnostics`): checks on open and on change and reports errors and warnings. `code` is the diagnostic code, `severity` is 1 for errors and 2 for warnings, `source` is `rana`.
- Hover: the type of the name and the `;;;` description just before its definition.
- Go to definition: names in namespaces (also in other files, and through aliases `A: B,`), bindings in `{ }` and `do { }`, variables in `case` patterns, lambda parameters. Names of the prelude give `null`.
- Completion: names visible at the position. After a trailing `.`, as in `List.`, the names in that namespace (also through aliases).
- Formatting (`textDocument/formatting`): the same result as `rana fmt`. `null` on a syntax error.
- Code actions (`textDocument/codeAction`): for a missing `,` (E0119), a quickfix that inserts `,` where the diagnostic points: right after the item, before the line break that the next item starts on.

- Positions: if the client lists `utf-8` in `capabilities.general.positionEncodings`, columns are UTF-8 bytes; otherwise they are UTF-16 code units. The chosen encoding is returned as `positionEncoding`.
- Libraries (A60): the folders of `libs` are checked with the program. Diagnostics in their files are published for those files, and hover and go to definition reach their names. A file of a library folder opened by itself is checked with its own folder (the server does not know which program uses it).
- Loading: when the folder of the opened file holds two or more `.rncl` files directly (not counting names starting with `_`) and the file is one of them, the whole folder is checked as one program, as `rana check` would. Otherwise (a file whose name starts with `_`, or the only file in its folder) the file is checked alone as a single source.
- Unsaved changes (the editor buffer contents) are used for checking. A check runs 0.3 seconds after the last change (changeable with `--delay seconds`; before hover, go to definition and completion it checks without waiting).
- When a syntax error prevents reading, hover and completion are answered from the last successful check.
- If the environment variable `RANA_LSP_LOG` is set, the time taken by each check is written to standard error.

### rana repl

```bash
rlwrap rana repl
```

Evaluates the input as a single source and prints the result (use `rlwrap` or similar for line editing and history).

- Bindings (`name: value`, type annotations, `type`, `alias`, `effect`, namespaces `Name: { }`) are remembered as definitions and can be used in later inputs. Redefining a name drops the earlier input that contained the previous definition.
- Any other input is evaluated as an expression by binding it to an internal entry. If its type is `Io`, it is executed.
- The `,` that ends the input may be left out (`x: 1` and `x: 1,` are the same). Inside one input, the items still need `,` (`x: 1, y: 2`).
- Continuation lines (`....>`) are read only while a bracket, a string or an interpolation `\(` is open (S2). Brackets inside strings and inside an interpolation's strings are not counted. A line with only spaces does nothing, and the previous input is never run again. An input (and `-e SOURCE`) is parsed on its own: a `)` that closes no bracket is the syntax error E0809, an input that ends inside a bracket is E0808, and errors point into the input, never into the lines Rana adds around it.
- `:type expr` shows the type, `:defs` the remembered definitions, `:reset` drops the definitions, `:quit` (or end of input) exits.

```
rana> sq: \(n Num). * n n
;; sq
rana> sq 12
144
rana> sq 1/3
1/9
rana> :type sq
Num -> Num
```

### rana doc

```bash
rana doc geo.rncl > geo.md
```

```bash
rana doc --prelude
```

Writes, as Markdown, the `;;;` comments on the lines directly before each definition, together with the definition's full name and type. With `--prelude`, the prelude is followed by the built-in functions (implemented in OCaml) with their declared types, by namespace. Without a file, reads the sources of the current folder. For a type, the constructors are also shown. Private names starting with `_` are shown only with `--with-private`. A program without an entry (a library) can be read. In a single source, the loose bindings are listed under `Main`.

### Editors

The tree-sitter grammar and queries (highlighting, indentation, text objects, locals) are in [rei78-4e/tree-sitter-ranuncula](https://github.com/rei78-4e/tree-sitter-ranuncula) (version 0.11.0 for Ranuncula 0.11). Put `rana` on your `PATH`.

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
comment-token = ";"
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
  (setq-local comment-start "; "))
(add-to-list 'auto-mode-alist '("\\.rncl\\'" . ranuncula-mode))
(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs '(ranuncula-mode "rana" "lsp")))
(add-hook 'ranuncula-mode-hook #'eglot-ensure)
```

Format with `M-x eglot-format-buffer`.

#### VS Code

`editors/vscode/` in this repository contains a minimal extension that only starts `rana lsp` (using [vscode-languageclient](https://code.visualstudio.com/api/language-extensions/language-server-extension-guide)).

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
code --install-extension rana-ranuncula-0.11.1.vsix
```

If `rana` is not on your `PATH`, set `ranuncula.ranaPath` to the location of the executable. Format with "Format Document"; the quickfix for a missing `,` is in "Quick Fix". There is no highlighting (the extension has no TextMate grammar).

## Browser version

The wasm version loaded by the playground. It is built with wasm_of_ocaml and used through the default export of the ES module `rana.js`.

```js
import rana from "./rana.js";
const r = rana.run(source, { stdin: "", args: [], maxMemoryBytes: 256 * 1024 * 1024 });
// r = { events: [{ stream: "out" | "err", text }], exitCode, value, diagnostics }
```

- `run(source, { stdin, args, maxMemoryBytes })`: `{ events, exitCode, value, diagnostics }`. `value` is the display of the entry when it is not `Io`, and `null` when it is `Io`. As with `rana run`, the source needs `project { entry: ..., },` (E0457 otherwise).
- `check(source)`: `{ diagnostics }`.
- `test(source)`: `{ results: [{ name, pass, message }], exitCode, diagnostics }`.
- `tokenize(source)`: `[{ from, to, kind }]`. kind is one of comment, doc-comment, string, escape, interpolation (the `\(` and `)` of a string interpolation), number, keyword (the 14 reserved words), type (names starting with an upper-case letter, also after `Name.`), sugar (`#record(`, `#copy(`, `#re(`, `%{`), wildcard (`_`), private (names starting with `_`), identifier, symbol (brackets, `:`, `,`, `\`, `@`, `->`, `<-`, `|`, `.`, `..`, `..=`). Negative number literals (`-3`) are number.
- `version`, `languageVersion`: `"0.11.1"`, `"Ranuncula 0.11 Beta"`.

- A diagnostic is `{ severity: "error" | "warning", message, from, to, code }`. `message` has the form `kind [code]: text`. Positions are UTF-16 code units from the start of the source. Diagnostics without a position (runtime errors) have `from` and `to` set to 0. An error with related positions (E0616, N113; the hint of S4, N121) also has `related: [{ from, to, message }]`. The browser version checks a single source, so E0615 (two files with bindings outside a namespace; N115) does not occur there. Message texts are escaped as in the command (S5).
- There is only one source (`main.rncl`), read in the same way as a file, so `run` needs `project { entry: ..., },`.
- Encoding: an unpaired surrogate in the source is a syntax error at its position (E0607). In `args` and `stdin`, each unpaired surrogate becomes one U+FFFD. Only `tokenize` replaces them before splitting, so that it never stops.
- Input and output: `Io.print`, `Io.println`, `Io.eprint`, `Io.eprintln` and `Debug.trace` (stream `"err"`) are appended to `events`. `Io.read-line`, `Io.read-lines` and `Io.read-all` read `stdin`, `Io.read-all-bytes` reads `stdin` encoded as UTF-8, and `Io.args` reads `args`. `Io.exit` stops execution and returns `exitCode`. `Io.now` uses `Date.now`, `Io.monotonic` uses `performance.now`, `Random.with-io` takes its seed from `crypto.getRandomValues`. The file and process functions (`Io.read-file`, `Io.write-file`, `Io.run`, `Io.glob`, etc.) raise `Fail.fail (IoError ...)`; `Io.current-dir` gives `"/"`; `Io.exists?`, `Io.file?` and `Io.dir?` give `False`; `Io.env` gives `None`. `exitCode` is the same as the native exit code.
- Extensions: a module with imports (WASI etc.) is an error at load time. Files cannot be read, so the only module usable with `extern` is the standard regular-expression extension (`regex.wasm`).
- Memory limit (`maxMemoryBytes`, default 256MB): checked against JS heap usage (`process.memoryUsage().heapUsed` on Node.js, `performance.memory` on Chrome's main thread). The limit is the given value plus the usage when evaluation starts, and execution ends with an out-of-memory error when it is exceeded 8 times in a row (checked every 65536 evaluation steps). Where usage cannot be measured (a browser Worker), it is estimated from the depth of the evaluation stack (512 bytes per frame).
- When an expression nested too deeply overflows the wasm stack (RangeError), a diagnostic with code `E0601` is returned instead of an exception. The API can still be used afterwards.
- Extensions are loaded with the synchronous `WebAssembly.Module`, so it is meant to run inside a Worker.

Build and test (OCaml 4.14, dune 3.20 or later, js_of_ocaml, js_of_ocaml-ppx and wasm_of_ocaml-compiler 6.5.0, zarith, binaryen, Node.js 22 or later):

```bash
sh browser/build.sh dist
```

```bash
sh browser/test.sh dist
```

The outputs are `rana.js`, `rana_web.js` (the wasm_of_ocaml loader JS), `code-*.wasm` (the main module) and `regex.wasm`. When a release tag is pushed, CI (`.github/workflows/browser.yml`) builds and tests them and attaches them to the GitHub release.

It is built from the same sources as the native version; only the environment-dependent part (`src/platform/`) is swapped. The browser version's arbitrary-precision integers come from the `wasm-latest` branch of [ocaml-wasm/zarith_stubs_js](https://github.com/ocaml-wasm/zarith_stubs_js) (imported into `browser/vendor/` at a pinned commit), and `int` is 31 bits.

## Layout

| File | Contents |
|---|---|
| `src/msg/` | Texts of diagnostics and runtime failures (0.27, D65). `Msg.p` in `msg.ml` pairs a code with a text. `messages.tsv` (code, text, category) is the list; `tools/gen_messages.py` checks that it matches the sources |
| `src/lexer.ml` | Lexical analysis (the 0.5 lexical rules: names, reserved words, symbols, `,`, numbers, strings with interpolation `\( )`, `;` comments). Whitespace is only space, tab and line break (A48); `,` is a token only in a block (E0117 inside brackets) |
| `src/numlit.ml` | Forms of number literals (decimal, hexadecimal, binary, digit separators, exponents, fractions, suffix `f`). Shared by the lexer and `Text.to-num` |
| `src/num.ml`, `src/rat.ml` | Arithmetic on `Num` (exact rationals, D61): truncation, floor, rounding, Euclidean division, powers, the `inspect` form, `Num.to-fixed`, correctly rounded `Num.to-float`. `rat.ml` is rationals over Z (reduced, positive denominator) |
| `src/xoshiro.ml` | The random generators xoshiro256\*\* and SplitMix64, and the rejection procedure of `Random.int` (reference "Random numbers") |
| `src/syntax.ml` | Parsing of the 0.5 syntax by recursive descent: items ended by `,` (E0119 with the position where it is missing), bindings and their right sides, definitions, namespaces `Name: { }` and aliases, `project { }`, `effect`, expressions, `case`, `do`, `handle`, ranges, patterns and types (with effect rows) |
| `src/desugar.ml` | Lowering of the 0.5 syntax to the core: lists `[ ]`, ranges, maps `%{ }`, effect declarations and `handle`, `|>`, string interpolation, `do` (with `then` and `pure`), `{ }` blocks (unordered bindings), lambda parameters with types and patterns, type definitions, `derive`, `deprecated`, `extern`, `#re(`, and namespace aliases |
| `src/types.ml` | Type representation, unification (undoable) and generalization |
| `src/checker.ml` | Namespaces and name lookup, expansion of `case`, `#record(`, `#copy(` and destructuring bindings (exhaustiveness and unreachable-arm checks), telling declarations from implementations, type inference, implementation selection by type (holes `_a` and `@Type`, the orphan check), translation to dictionary passing, generation of the intermediate representation |
| `src/runtime.ml` | The intermediate representation and the call-by-need evaluator. Continuations are pushed onto an own array stack (variables are referenced as "the k-th slot, n frames out") |
| `src/io_exec.ml` | Runs the `Eff {Io}` value of the entry: the operations left unhandled are performed (the effect machine is `Prims.run_eff`) |
| `src/extern.ml` | Value passing for wasm extensions (reference "Value passing format"), the function values of `extern`, and the functions `Regex.*` of the standard extension (regular expressions) |
| `src/highlight.ml` | Token splitting for highlighting (the browser version's `tokenize`; never stops on errors) |
| `src/fmt.ml` | Formatting for `rana fmt` |
| `src/pathfns.ml` | `Path.*` and pattern matching for `Io.glob` (D51) |
| `src/platform/` | The interface for the environment-dependent part (the dune virtual library `rana_platform`). `wasm.mli` (loading and calling extensions) and `sysio.mli` (clock, random, environment variables, files, `Io.run`, memory usage) |
| `src/platform/native/` | The native implementation. `wasm.ml` and `wasm_stubs.c` (C stubs calling `wasmhost`), `sysio.ml` (Unix), `sys_stubs.c` (the clock for `Io.monotonic`). Embeds the standard regular-expression extension |
| `src/platform/browser/` | The browser implementation. Extensions use the JS WebAssembly API; input and output follow the agreement with the playground |
| `browser/` | The browser version (wasm_of_ocaml): the entry `rana_web.ml`, the ES module `rana.js`, `build.sh`, `test.sh`, the tests run on Node.js (`browser/test/`), and `vendor/zarith_stubs_js` for arbitrary-precision integers |
| `wasmhost/` | A Rust library wrapping wasmtime and wasmtime-wasi (WASI 0.1) that exposes module loading and function calls as C functions |
| `stdext/regex/`, `stdext/regex.wasm` | Standard extension: regular expressions (a wasm32 module wrapping Rust's `regex`). `regex.wasm` is embedded into Rana at build time. Rebuild it with `stdext/build.sh` |
| `tests/ext/` | Sources of wasm modules for tests (`tests/ext/build.sh` builds them into `tests/cases/wasm_modules/`) |
| `src/prims.ml` | Built-in functions (`Num.add` etc., the private API) and input/output handling |
| `src/grapheme.ml` | Splitting into grapheme clusters (UAX #29) |
| `src/unicode_data.ml` | Unicode 18.0 character property tables (generated; built by `tools/gen_unicode.py`) |
| `src/prelude.rncl` | The prelude (standard types, operators, `inspect`, tests; written in Ranuncula and embedded at build time) |
| `src/printer.ml` | Prints the value of the entry according to its type |
| `src/driver.ml` | Overall flow, sources to load and `project { }`, the entry, test execution, memory limit and GC settings |
| `bin/rana.ml` | The command line (`rana`) |
| `bin/tools.ml` | Tool commands (`rana fmt`, `rana repl`, `rana doc`) |
| `bin/lsp.ml`, `bin/json.ml` | `rana lsp` (the LSP server) and its JSON |
| `editors/vscode/` | A minimal VS Code extension using `rana lsp` |
| `tests/large_test.ml` | Large inputs (100,000 lines, deep nesting) |
| `tests/run_tests.ml` | Runs `tests/cases/*.rncl` and compares them with the expected results |
| `tests/fmt_test.ml` | Expected results of `rana fmt` (`tests/fmt/`), unchanged syntax trees, idempotence |
| `tests/lsp_test.ml` | `rana lsp` (initialization, diagnostics, hover, go to definition, completion, formatting, the quickfix for a missing `,`) |
| `tests/cli_test.ml` | The command line (exit codes, `Io.args`, the entry requirement, `fmt`, `repl`, `doc`) |
| `tests/random_test.ml` | Compares the random generators with published reference values (xoshiro256\*\*, SplitMix64) |
| `tests/grapheme_test.ml` | Checks grapheme splitting against every case of the official Unicode 18.0 test data `tests/unicode/GraphemeBreakTest.txt` |

## Implementation notes

A guided tour of the implementation (the pipeline, the intermediate code, the optimizer, the evaluator, debugging and measuring) is [docs/implementation.md](docs/implementation.md).

### From the 0.5 syntax to the core
The lexer (`src/lexer.ml`) and the parser (`src/syntax.ml`) read the 0.5 syntax. Line breaks and indentation have no meaning (A48): the lexer emits `,` as a token in a block, and the parser requires one after every item, also the last one. When an item does not end where it should, the parser reports E0119 at the end of the item, before the line break that starts the next item: inside an item that fails to parse, it looks for the first line, at the item's own bracket depth, that starts like an item (`name:`, `name <-`, `name@`, `type`, `alias`, `effect`, `project`). `src/desugar.ml` lowers it to the same core that the checker and the evaluator of 0.1 used: lists, maps, `|>`, string interpolation, `do` (into `then` and `pure`, chosen by type), blocks, lambda parameters with types and patterns, type definitions with `derive`, `deprecated`, `extern` and `#re(`. `case`, `#record(`, `#copy(` and destructuring bindings are expanded by the checker, which needs the types to do so.

- The right side of a binding is classified as a type annotation or a value by the rules of the specification (A13-2). This needs to know which upper-case names are types, so the type names of all sources are collected before parsing.
- In a `{ }` block and directly in a namespace, the bindings are unordered. They are checked per group of mutually referring bindings (strongly connected components). A binding that refers to itself, directly or through other bindings, must have a right side that starts with `\`, a constructor application or a list literal; otherwise it is the error E0530 (E0531 for a destructuring). This is judged by the written form, not by the type (A35).
- `do { }`: `x <- e` and the items without a name are joined with `then`, the last item is the result, and `x: e` items are ordinary bindings (A18). `then` and `pure` are names with implementations per type (`List`, `Maybe`, `Result e`, `Eff r`), so `do` works for all of them; the holes `_m` in their annotations take type arguments (A18). When the right side of `<-` is a `Result`, the checker decides at the end of the definition: if the `do` is an `Eff` (or its type is not decided otherwise), the line becomes `Fail.from-result e` (A43-8); otherwise it is the `Result` itself.

### Effects (A43)
- `Eff row a` is a type whose first argument is an effect row, with the effects separated by spaces (A51): `{Io (Fail Error)}` or `{(Fail e) ..r}`. A `,` in a row is the error E0386. Rows are printed with `Io` first and the others by name. Rows are unified as in Koka (the effects in any order, one row variable as the tail). `Io a` is an alias of `Eff {Io} a`.
- An operation `E.op` of `effect E a { op: T1 -> T }` has the type `T1 -> Eff {(E a) ..r} T`. Using a name opens the closed rows in positive positions of its type, so a computation with fewer effects can be used where more are expected. When a definition is generalized, a row variable that occurs once (in a positive position) is closed again, so types read `Eff {Io (Fail Error)} Num`.
- `handle c | E.op p -> body` removes `E` from the row of `c` when the arms handle all operations of `E` (`Io` is never removed). An arm body whose type is not `Eff` is wrapped in `pure`.
- Evaluation: an `Eff` value is a description (`pure`, `then`, an operation, a handler). `Prims.run_eff` runs it with an explicit list of frames, so long `do` chains use constant stack. An operation searches the frames for the innermost handler of its effect; the arm receives the arguments and a resumption, which holds the captured frames and may be used once (R0009 for a second use; N97). When the same arm clearly uses `resume` twice (in sequence, not in different branches of a `case` and not inside a lambda), the check gives the warning W0015. Operations left unhandled at the entry are `Io` operations and are performed by Rana. The failure of an `Io` function (`Err e` of the action) becomes the operation `Fail.fail e`.

### Implementation selection by type
- A name with implementations is declared with holes: `inspect: _a -> Text`. Implementations are written `inspect@Point: ...` (A8). Only the holes choose the implementation; the other type variables do not take part.
- A constraint is recorded for each occurrence of a name and resolved at the end of the definition. If the types at the holes are known, the implementation is chosen on the spot; otherwise the constraint becomes a dictionary argument of the definition (`where a has inspect`). If no implementation fits, it is an error; if the type is ambiguous, the error E0468 suggests `@Type`, and `name @Type` chooses the implementation explicitly.
- An implementation must be written in the namespace of the name or of the type; otherwise it is an orphan and an error (A8-5).
- A declaration can have two or more kinds of holes (A58): `convert: _a -> _b,`. Its implementations write a type for every hole, in the order the holes first appear in the declaration (`convert @Num @Text: ...`; another number of types is E0563), and the instance is chosen by the whole declared type, as for one hole. At a use, `@` is written for every hole or for none (E0564: `convert @Num @Text 3`, which is `At (At (convert, Num), Text)` in the core). Such a name never becomes a dictionary argument: when its constraint is resolved at the end of the definition and a hole is still a type variable, it is the error E0565 (`display (convert 3)`, or `\x. convert x`), and `where a has convert` is E0566 before the body is checked. It cannot be listed in `(has ...)` (E0567). Two implementations for the same types are E0469, as for one hole.
- Inside the body of an implementation, a use of the same name at the same type is a recursive call to itself. Re-entering the evaluation of the same implementation with the same dictionaries while it is being evaluated stops with R0004.

### Types of what values can do, `(has ...)` (A61)
- `(has n1 n2 ...)` is a type constant per set of names (the order does not matter; a name written twice is E0557). Its names must have per-type implementations (E0556) whose declaration has the hole as one whole argument and nowhere else, not in the result (E0558): `inspect`, `display` and a program's `area: _a -> Num` can be listed; `=`, `<`, arithmetic, `map` and a name whose hole is only in the result cannot. In printed types the names are full names, as in `(has Main.area)`.
- A value of `(has A B)` is an array: the value, then the implementation of each name for the value's type (by the order of the full names). For each name, the type gets an implementation that takes the implementation from the array and calls it with the value, so `map inspect xs` on `List (has inspect)` chooses the implementation of each element at run time. The implementations are added when the type is first written, and removed before the next program is checked.
- Values are wrapped only at places checked against a written type with `(has ...)`: the right side of a binding whose annotation has `(has ...)` (at the top level, in a `{ }` block and in `do`), and the arguments at a parameter whose type has `(has ...)` (from an annotation or a constructor field). In such a right side the places are the value of a lambda body, of a block, of each `case` arm, each element of a list or map literal (also of a list inside it), the right side of each `<-` and the last line of `do`. At a place, the checker first infers the value, and decides at the end of the definition: where a `(has ...)` type meets another type, the value is wrapped, with the implementations found as for any use of the names (a missing implementation is E0560, `Main.Rect has no implementation of inspect, so it cannot be packed as (has inspect)`, or E0561 when a part needs it, as `Rect` inside `Maybe Rect`; a type variable of the annotation needs `where a has name`). Inside `List`, `Maybe`, `Result`, `Pair`, `Array`, `Map` (values) and `Eff` (result, and the failure type of `Fail`), the parts are converted one by one (`Result FileError Text` at `Result (has display) Text` changes the error with `Result.map-err`; an `Eff` with `Fail Error` at `Fail (has display)` is handled and fails again with the wrapped value). A `<-` on a `Result` in an `Eff do` becomes `Fail.from-result` first. A value of `(has A B)` at `(has A)` keeps its value and takes the implementations it needs (E0559 when one is missing). Inference never makes a `(has ...)` type by itself: `[1 "a"]` without an annotation is still E0548.
- Programs without `(has ...)` do not change: the checker looks for places only in definitions whose annotation has `(has ...)`, and for arguments only once such a type has been written.

### Strict fields (A62)
- `!` before the type of a constructor field (`| Point !Num !Num`, `(count !Num)`, `!(List Num)`) makes the field strict. The lexer reads `!` at the start of a word, before a character that is not a symbol character, as the token `!` (`!=` stays a name); `!` outside the constructors of a `type` is the error E0390, found before other syntax errors, and `(name !List Num)` is E0392 (the type after `!` is one atom).
- A constructor with strict fields is the usual Scott-encoded function, whose body evaluates the strict fields with the internal built-in `#strict` (the same as `strict`: to weak head normal form) before it gives the value. So a partial application, which is a closure, evaluates nothing, and `#record` and `#copy`, which apply the constructor, behave the same. Pattern matching, `=`, `inspect` and accessors do not change.

### Patterns
`case` arms are tried from top to bottom. Exhaustiveness and unreachable arms are checked with a pattern matrix (usefulness check), with an example of a missing case. List patterns have a front mode `[x y ..rest]` and a back mode `[..init y z]` (A22).

### Evaluator (reference "Evaluation")
Lazy evaluation (call-by-need) where arguments are passed as thunks. The evaluator pushes "what to do next" (continuation frames) onto its own array rather than the OCaml stack, and grows it by copying into an array of the next Fibonacci size when it is full. So the depth of non-tail recursion is limited only by available memory, regardless of the OS stack size (8MB etc.). Reaching the limit stops with an out-of-memory error.

- A function application moves into the body without pushing a frame.
- Evaluating a thunk pushes an update frame that stores the value. If the frame on top is already an update frame, the new thunk is made a forwarder to the previous thunk instead of pushing. The evaluation of the arm chosen by `case`, or by case analysis with a sum-typed value such as `Bool` at the head, is the value of the outer thunk itself, so tail positions are evaluated in constant space without changing the meaning.
- For built-in functions, the evaluator evaluates the strict arguments first and then calls them. `strict a b` evaluates `a` and then evaluates `b` in tail position. `strict` evaluates `a` to weak head normal form; `strict-deep a` (N108) evaluates the whole value, the fields inside constructors and the elements of `Array`, `Map` and `Set` included, and returns it. It does not evaluate function bodies. It does not look for cycles, so it does not finish on infinite data, including a value that refers to itself (`ones: Cons 1 ones`; N110). `strict (strict-deep acc) next` keeps an accumulator of records from holding unevaluated fields.
- `List.sum` and `List.product` are names with implementations, for `Num`, `Float` and `Text` (`sum` only) (0.26 C-8).
- When evaluation fails, the thunks being evaluated are restored (so that in test execution a failed test does not affect later tests).

### Input and output
`Io.println` and the like only return an operation of the effect `Io` (an action: a name and the function to run) and do nothing. When the entry has type `Eff {Io}`, `src/io_exec.ml` runs the value with `Prims.run_eff`, performing each `Io` operation that reaches it. A handler can also receive `Io` operations (`| Io.println t -> ...`); `Test.run-io` runs a computation with given input lines and collects the output lines. It decides by the operation itself, not by its name: only the standard input and output operations of `Io` are run, and any other operation that reaches it (another `Io` operation, or an `extern` function, whatever its name) is the runtime failure R0010. New kinds of actions can be added just by adding built-in functions that return an action, without changing the machine.

### wasm extensions (reference "Extensions")
A binding `name: extern "file" "function"` with a type annotation becomes a definition with an internal name; at the type-checking stage the following is checked before it becomes a value of the same form as a built-in function.

- The type is a concrete function type whose arguments and result are only `Num` `Bytes` `Float` `Text` and types defined with `type` (recursive types are represented by making the value-passing type cyclic). `Eff {Io}` (or `Io`) is allowed only as the outermost result.
- The module is loaded with wasmtime, and it is checked that the value-passing version (the result of `ranuncula_abi_version : () -> i32`) is 2 (D55; version 2 since 0.23), that the only imports are WASI 0.1 (`wasi_snapshot_preview1`), that the result is `Io` if there are imports, and that the function and `alloc` are exported. The version is read from an instance created just for that purpose (`_initialize` is not called; imports are filled with functions that trap when called). A module that does not export it, or that returns anything other than 2 (including version 1 up to 0.22), is a load-time error (exit code 2). The standard extension `stdext/regex.wasm` and the test extensions (`tests/ext`) export this function too. There is no library for extension authors yet (an extension writes `#[no_mangle] pub extern "C" fn ranuncula_abi_version() -> i32 { 2 }` itself).

Value-passing format (version 2; all numbers little-endian; reference "Value passing format"):

| Type | Format |
|---|---|
| `Num` | 1 sign byte (0 for zero or positive, 1 for negative), the byte count of the numerator's absolute value (u32), the bytes of the numerator's absolute value (least significant first), the byte count of the denominator (u32), the bytes of the denominator (least significant first). Reduced, with denominator 1 or more. For integers the denominator is `01 00 00 00 01` (length 1, value 1) |
| `Bytes` | The byte count (u32) and the bytes as they are |
| `Float` | 8 bytes of IEEE 754 double precision |
| `Text` | The byte count (u32) and the UTF-8 bytes |
| Types defined with `type` | The constructor index (u32) and the values of each field |

If the denominator of a `Num` received from a module is 0, Rana treats it as a result that does not fit the type (a runtime failure); if it is not reduced, Rana reduces it.

Migrating from version 1 (up to 0.22): a function returning `Num` (formerly `Int`) appends the denominator after the numerator, and `ranuncula_abi_version` returns 2. A function receiving `Num` reads the denominator after the numerator (even a function that accepts only integers should check that the denominator is 1).

A non-function `Io a` type (example: `(Io Num)`) can also be declared; when that `Io` is executed, the function is called with an empty byte sequence as its argument.

Values are written and read with an own stack, so even long lists do not use the OCaml stack. A function declared without `Io` gets a fresh instance on every call if the module has no imports. Functions declared with `Io`, and functions of modules with imports, keep using one instance per file for the whole run (0.26 C-2; separate from the instances created for functions without `Io`). If the module exports `dealloc : (i32, i32) -> ()`, it is called with the locations of the argument and the result after the result is read (D-3). If the module exports `_initialize`, it is called once when an instance is created (for modules without imports, on every re-creation; N37). Traps and results that do not fit the type are runtime failures. WASI `proc_exit` exits with the exit code as `Io.exit` does (wasmtime's `proc_exit` traps for 126 and above, so Rana replaces it).

### Num (exact rationals; reference "Arithmetic rules", D61)
A `Num` value has two forms. A number with denominator 1 is `VInt` (zarith's `Z.t`); others are `VRat` (numerator and denominator from `src/rat.ml`, reduced, denominator 2 or more). `Runtime.num_v` chooses the form of a result by its denominator, so the same number always has the same form.

- Fast path for integers: built-in functions such as `+` `-` `*` `Num.quot` `mod` and comparisons compute with `Z` when both sides are `VInt`, without rational arithmetic. `/` returns `VInt` when integers divide exactly.
- Position arguments (`List.get`, `Text.get`, `Array.get`, `Array.set`, `Text.slice`, `Bytes.get`, `Bytes.slice`) are out of range (`None`) for a `VRat`. Count arguments (`List.take` etc.) are truncated toward 0 (`List.take` and the like go through the internal name `#Num.trunc` in the prelude).
- The exponent of `^` is also truncated toward 0. A non-integer number literal as the exponent is a warning (when `^` refers to the initial environment's). A power whose exponent's absolute value exceeds 2^40 is an out-of-memory error.
- `Num.to-float` computes, as an integer, a quotient of more than 64 bits from the numerator and denominator, uses the remainder as the lowest (sticky) bit, and then rounds to `Float`, giving the nearest value (ties to even). If the result is in the subnormal range (absolute value below 2^-1022), it rounds directly to a multiple of 2^-1074 to avoid double rounding. `Float.to-num` is the exact value of the `Float`.
- `inspect` gives an exact decimal if the denominator's prime factors are only 2 and 5, and a fraction otherwise.
- `Num.div` is exact division (the same as `/`), and `Num.quot` is the quotient of Euclidean division (0.26 B-8).
- `Text.to-num` gives `Err OutOfRange` for numbers whose exponent's absolute value exceeds 1,000,000 (A-8; an implementation limit allowed by the reference).

zarith's `Q` is not used because of linking the browser version (to keep the combination with the bundled `zarith_stubs_js` small). `wasm_z_cdiv` and `wasm_z_fdiv` in the bundled `zarith_stubs_js` required functions that do not exist in JS, and using `Z.cdiv` (used by `Math.ceil`) failed to link, so they were rewritten with BigInt only (`browser/vendor/zarith_stubs_js/README.md`).

### Bytes and debug.trace (D64, D62)
`Bytes` is a built-in type whose values are OCaml strings (`VBytes`). `Bytes.of [...]` makes a value from a list of numbers (each truncated to an integer and taken modulo 256). It has implementations of `=`, `inspect`, `partial-compare` and `compare` (lexicographic) (`partial-compare` is N73 of 0.24). `Debug.trace msg x`, when evaluated, writes `msg` and a line break to standard error (in the browser version, an event with stream `"err"`) and evaluates `x` in tail position.

### Regular expressions
`Regex` is a built-in type whose contents are a validated pattern string. `Regex.*` calls the functions of the standard extension `stdext/regex.wasm` embedded in Rana, with the same value-passing format as `extern`. `#re("...")` calls `compile` of the standard extension at the syntax stage to validate it. The agreement with the standard extension (the module function names `compile` `matches` (for `Regex.matches?`) `find` `find_all` `groups` `named_groups` `replace` `split`; `Regex` is the pattern's `Text`; `compile` returns `Result Text Unit`) is as in the reference section "Regular expressions". `named_groups` returns a list of pairs in name order, and Rana turns it into `Map Text Text` (D43).

### Map and Set (reference "Map", "Set")
`Map` and `Set` are built-in types whose contents are weight-balanced trees written in OCaml (Adams' method, delta 3, ratio 2; `src/coll.ml`). Nodes store their size, so `length` of a `Map` or a `Set` takes constant time. The internal form is not visible to user programs. For functions that compare keys (`Map.insert` etc.), the wrapping prelude function passes the `compare` implementation to the built-in function (`#map.insert` etc.), which calls it through the evaluator (N47: functions that do not compare do not require `compare`). If the `compare` implementation directly calls a built-in function (`Num`, `Text`, `Bytes`), it is called without going through the evaluator. Keys and elements are evaluated to weak head normal form when inserted into the tree (N48); values are kept lazy. The values of `map` over a `Map` are lazy. `fold` over a `Map` (its values) and a `Set` evaluates the intermediate value to weak head normal form at each step (N53). `%{ }` is lowered to `Map.of`, and literal keys with the same value (numbers compared by value, strings by their unescaped contents) are errors.

In 0.19.0 they were written in Ranuncula in the prelude, but 100,000 insertions took 19 seconds, so they were made built-in (about 1.5 seconds for the same work).

### List.*, Text.*, Array.*
- `filter`, `length` and `to-list` are common names too (A59): `filter` for `List`, `Array`, `Maybe`, `Set` (the order stays, so no comparison is needed) and `Map k` (by the values); `length: _a -> Num` for `List a`, `Array a`, `Set a`, `Map k v` (pairs) and `Text` (grapheme clusters), so `(has length)` works; `to-list` for `List`, `Array`, `Set`, `Maybe` and `Map k` (the values in the order of the keys). Their bodies are the built-ins `#List.filter`, `#Text.length`, `#Map.size` and so on, which replaced `List.filter`, `Text.length`, `Map.size` and the other removed names. `Set` has no common `map` (A66) and `Text` no `filter` or `to-list` (A64): `Text.graphemes` makes a list of grapheme clusters.
- `map` and `fold` are common names with implementations for `List`, `Array`, `Maybe`, `Result e`, `Map k` and `Eff r` (`map`) and `List`, `Array`, `Maybe`, `Set` and `Map k` (`fold`, from the left and strict) (A47). There are no `List.map`, `List.fold`, `Array.map`, `Map.map` and the like.
- `List.*`: frequently used functions (`List.range` `reverse` `sort-by`, the bodies of `length` and `filter` for lists, the bodies of `map` and `fold` for lists, and the bodies of `unique` `maximum` `minimum`) are built-in functions (`src/coll.ml`); the rest is Ranuncula in the prelude. All functions that return a new list build it lazily (built-in functions too make the rest of the list "an unevaluated thunk calling the same built-in function"). So they combine with the infinite lists of `List.iterate`. Functions that look at all elements loop in OCaml, or in tail calls that evaluate the intermediate value with `strict`, so they do not use stack in proportion to the length. `fold` over a list (and over an `Array`, which uses it) evaluates the result of `f` to weak head normal form at each step (N53; the initial value is not evaluated if `f` does not use it). `List.fold-right` keeps intermediate values lazy. The string-searching functions of `Text.*` (`starts-with?` `ends-with?` `contains?` `index-of` `replace` `split`) search for matches as bytes and count only those whose both ends are at grapheme boundaries of the target (N51). `List.sort-by` is a stable sort.
- `List.sum` and `List.product` have implementations per element type (`Num`, `Float`, and `Text` for `sum`).
- `Text.*`: all built-in functions (`src/textfns.ml`). Positions and lengths are counted in graphemes. `Text.upper` and `Text.lower` use the Unicode 18.0 Simple_Case_Mapping table (generated by `tools/gen_unicode.py`).
- `Array.*`: in the prelude, by converting to a list and computing with `List.*` (`length` of an `Array` and `Array.get` are built-in).

### display
`display` has implementations that return `Text` unchanged and, for the other prelude types, the same string as `inspect` (`Float` without the suffix `f`). `derive display` creates the implementation `\x. inspect x`. String interpolation `"\(e)"` (A52) applies `display` to the value of the expression and joins the parts with the internal `#Text.concat`.

### Large inputs
Lexing, parsing, sugar expansion and type checking do not use stack in proportion to the size of the input. OCaml's `List.map`, `@` and the like are replaced with tail-recursive versions (`src/tailrec/`), and the sets of names in the checker are looked up in hash tables. A list `[ ]` with many elements is split into groups of 64 and concatenated. The nesting depth of expressions (brackets, long `|>` chains, etc.) has a limit; on overflow it becomes the error E0601 ("implementation limit: the expression is nested too deeply to check") (native converts `Stack_overflow`, the browser converts RangeError). The tests are `tests/large_test.ml` and `browser/test/large.mjs` (100,000 lines etc.).

### Random numbers
`Seed` is a built-in type whose contents are the xoshiro256\*\* state (four 64-bit values). `Random.seed-of n` feeds `n mod 2^64` to SplitMix64 to make the state. `Random.int` follows the reference's procedure (take `k` 64-bit values, the first as the most significant, and retry if the result is at or above the largest multiple of `n` not exceeding `2^(64k)`). `Random` is an effect (A68-26): `Random.with-seed seed c` handles `Random.int` and `Random.float` by passing the state from one draw to the next, and `Random.with-io c` does the same with a seed of 32 bytes of `/dev/urandom` (the internal `#Io.seed`). `Random.float` divides the upper 53 bits of one 64-bit value by `2^53`.

### Strings
Lengths and positions are counted in grapheme clusters (UAX #29, Unicode 18.0). The property tables were generated by `tools/gen_unicode.py` from the data of the npm package `@unicode/unicode-18.0.0` (the package's code is not executed; only the encoded ranges are read). All of the official Unicode 18.0 test data (`tests/unicode/GraphemeBreakTest.txt`, 853 cases) passes.

## Items the specification leaves to Rana

- Display of values without `inspect` (in a failed test): functions are `<function>`, values of types the full name of the constructor.
- Memory limit: default is half of physical memory (4GB if unknown). Changed with `--max-memory` or `RANA_MAX_MEMORY` (N118: `none` lifts the limit; an invalid `RANA_MAX_MEMORY` is the error E0802 where it is read; N123, N124).
- Control characters in diagnostics and test reports (S5): every character below U+0020 except line feed and tab, U+007F and U+0080-U+009F are written as in `inspect` (`\n`, `\u{1B}`). `inspect` itself writes the same range in strings as `\u{...}`, except `\n`, `\t` and `\r` (N119), and also other invisible characters (such as U+00A0 and U+200B) as in the 0.1 reference; the result read back as source gives the same value. In a quoted source line a tab is kept so that the caret lines up; in message texts it is written `\t`. Bytes that are not UTF-8 are shown as U+FFFD.
- Printed types (`rana check`, diagnostics) are cut off after 400 nodes, and the rest is written `...`. Types are kept as shared graphs while checking, so a type that doubles at each step (`f1: \x. f0 (f0 x)`, ...) costs the size of the graph, not of the printed tree.
- Notes (related positions) have no codes of their own (N116); their texts are kept in `src/msg/messages.tsv` under the parent code (`E0616.note`), and `tools/gen_messages.py` checks them. The hint of S4 (wrap the right side in parentheses) is such a note, at the binding, added to the original error (E0296, E0451, E0407, E0262, E0408 or E0409), which keeps its code (N121); E0509, its code in 0.7, is retired.
- wasm extensions: under an address-space limit (such as `ulimit -v`), wasmtime reserves only the memory a module uses (no 4 GiB reservation and no guard pages; accesses are bounds-checked, which is slower), so extensions also run there. Without a limit the default reservation is kept. The limit is read from `/proc/self/limits`, so this works on Linux only: on other systems (macOS, Windows) the default reservation is always used, and under an address-space limit loading an extension can fail with E0703.
- The language server answers a message it cannot read (a bad `Content-Length`, JSON it cannot parse, nesting too deep) with the error -32700 and goes on; an exception while handling a request is the error -32603.
- WASI imports: wasmtime-wasi preview1. Standard input and output are inherited, and the current directory is opened as `.`. Arguments and environment variables are the same as those visible through `Io.args` and `Io.env`.
- How the state of a module declared without `Io` is reset: a fresh instance on every call. Results are not cached.
- How `Io.run` finds programs: searches `PATH` (as `execvp` does). The exit code of a program ended by a signal is 128 + the signal number.
- `IoError` description: the path and the OS error description.
- `Io.glob`: `*` also matches a leading `.`. `**` does not descend into symbolic-link folders.
- Origin of `Io.monotonic`: the origin of the OS `CLOCK_MONOTONIC`. Seed of `Random.with-io`: 32 bytes of `/dev/urandom`.
- Depth limit of implementation search: 64.
- Warnings are written to standard error. There is no way to suppress them yet.
- `rana test`: results are `ok   full-name` / `FAIL full-name: reason`, followed by `;; tests: N, passed: M`. The failure reason of `Test.eq` is `description: actual X, expected Y`.

## Questions to the specification

Things the specification does not say, or that can be read two ways, are reported to the specification side as "questions to the specification" with a reproducing program (N141- for 0.11.1; N138-N140 were for 0.11.0, answered in 0.11.1; N133-N137 were for 0.10.0, answered in 0.11; N126-N132 were for 0.9, answered in 0.9.1; N123-N125 were for 0.8.0; N117-N122 were for 0.7, N110-N116 for 0.6; N104-N109 were for 0.5, N95-N103 were for 0.4, N88-N94 for 0.2, N84-N87 for 0.1). Those with a decision are added as tests to `tests/cases/`. The command-line tests (exit codes, the entry requirement, `Io.args`, the project folder, files starting with `_`, running a file with a `#!` line) are in `tests/cli_test.ml`.

Writing tests (`tests/cases/`):
- A single file, or a folder (loaded as a program; the expected result is written in `main.rncl`).
- Directive lines start with `;; `.
- `;; expect: value` (the printed value) or `;; error: code` (an error with that code, such as `E0447`) on the first line. If it is not of the form of a code, the error text is checked for containing the string.
- `;; warning: code` (that warning is reported), `;; no-warning` (no warnings).
- `;; stdin-noeol` (no line break at the end of standard input).
- `;; mode: test` and a sequence of `;; out: line` (the output of the test command). `;; mode: check` likewise compares the output of the check command (`Name: Type` lines).
- A sequence of `;; out: line` is also used for standard output when the entry is `Io`. A sequence of `;; stdin: line` becomes standard input, and when it ends with `Io.exit` a final line `[exit N]` is added.
- The tests of the examples of the 0.2 specification are named `s2_*` (rewritten in 0.5 syntax). The tests of the 0.4 specification are named `f04_*` (`f04_eff_*` hold the rules of effects). The tests of the 0.5 specification are named `f05_*`; `f05_spec_*` hold its examples. The tests added for 0.6 are named `v30_*` and `v31_*`, those for 0.7 `v32_*`, those for 0.8 `v33_*`, those for 0.9 `v34_*` (`v34_a61_*` for `(has ...)`), those for 0.9.1 `v35_*`, those for 0.10 `v36_*` (`v36_a58_*` for two or more kinds of holes, `v36_a59_*` for the common names, `v36_a62_*` for strict fields), those for 0.11 `v37_*` (`v37_a71_*` for full names on the left of an implementation, `v37_a68_*` for the review of the standard library), and those for 0.11.1 `v38_*`. A case test can also require notes of the error with `;; note: text` lines. The reproducers of the adversarial testing fixed in 0.7 (crashes, memory and time that grew too fast) are in `tests/adversarial_test.ml`; the speed items check that the time for an input 4 times larger stays well under 16 times.

## Out of scope or not supported

- What the specification puts out of scope (types as values, calendars and time zones, etc.).
- A persistent vector for `Array` (currently updates copy the array in O(n)).

## Built-in functions (private API)

The built-in functions, under the names of the 0.11 reference. The target of the operation (a string or an array) is the last argument. Names starting with `#` are internal: the prelude uses them, and a program cannot write them (the operators `+ - * / ^ = < > <= >=` and `~` are the public names of `#Num.add` and the like).

- `Num.quot to-float to-fixed checked-div checked-mod integer? numerator denominator`
- `Float.to-num total-compare to-fixed`, and `Float.inf`, `Float.nan` in the prelude
- `Math.pow` (`Math.abs floor ceil round round-away sqrt exp log sin cos tan` are prelude names with implementations for `Num` and `Float`; `Math.pi` and `Math.e` are values)
- `Random.seed-of`; `Random.int`, `Random.float`, `Random.with-seed` and `Random.with-io` are the effect `Random` of the prelude, over the internal `#Random.int` and `#Random.float`
- `Io.print println eprint eprintln read-line read-all read-all-bytes read-file write-file read-bytes write-bytes remove-file make-dir args exit run now monotonic env list-dir exists? file? dir? real-path current-dir glob` (`Io.read-lines` is in the prelude). The functions that can fail (`read-file write-file read-bytes write-bytes remove-file make-dir run list-dir real-path glob`) have types like `Text -> Eff {Io (Fail Error)} Text`. `Io.now` and `Io.monotonic` give milliseconds (`Io.monotonic` with the fraction of a millisecond)
- `Eff.run`, `Test.run-io`; `Fail.fail` and the other names of `Fail` are in the prelude
- `Path.join join-all split parent name stem extension with-name with-stem with-extension absolute? normalize relative-to under?` (computed on strings only, without looking at the file system)
- `Text.get slice code-points to-num join split lines words graphemes trim trim-start trim-end upper lower starts-with? ends-with? contains? index-of replace repeat pad-start pad-end` (the length of a `Text` is the common `length`; `empty?`, `reverse` and `cat` are common names)
- `Bytes.get slice of to-nums of-text to-text to-hex of-hex` (`length`, `empty?` and `cat` are common names)
- `Debug.trace`
- `Array.empty push get set of` (the other `Array.*` are in the prelude)
- `List.range sort-by` (the other `List.*` are in the prelude)
- `Map.empty singleton to-pairs keys of map-with-key filter-with-key`, `Set.empty singleton` (`length`, `filter` and `to-list` of a `Map` and a `Set` are common names)
- `Regex.compile matches? find find-all groups named-groups replace split`

## License

Ranuncula and Rana are licensed under the Mozilla Public License 2.0 (MPL-2.0). See [LICENSE](LICENSE).
