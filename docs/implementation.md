# How Rana works

A guided tour of the implementation, for people who want to read or change it. The README's "Implementation notes" list the rules each part follows; this text follows one program from source to result and points at the code on the way.

1. [The pipeline](#1-the-pipeline)
2. [Reading the source](#2-reading-the-source)
3. [Lowering to the core](#3-lowering-to-the-core)
4. [Checking types and producing code](#4-checking-types-and-producing-code)
5. [The intermediate code](#5-the-intermediate-code)
6. [The optimizer](#6-the-optimizer)
7. [The evaluator](#7-the-evaluator)
8. [Built-in functions and the prelude](#8-built-in-functions-and-the-prelude)
9. [Effects and input/output](#9-effects-and-inputoutput)
10. [Debugging aids](#10-debugging-aids)
11. [Measuring performance](#11-measuring-performance)
12. [Common changes](#12-common-changes)

## 1. The pipeline

```
source text
  -> src/lexer.ml      tokens
  -> src/syntax.ml     syntax tree (Syntax.item, Syntax.expr)
  -> src/desugar.ml    core tree (Core: fewer forms, names not yet resolved)
  -> src/checker.ml    types, implementation selection, case expansion; produces Runtime.code
  -> src/optimize.ml   simplified Runtime.code
  -> src/runtime.ml    lazy evaluation
  -> src/printer.ml    inspect / display of the result, or src/io_exec.ml for an Io entry
```

`src/driver.ml` runs these steps for a set of sources (`Driver.run_sources`). The prelude (`src/prelude.rncl`) goes through the same steps first, and its results are kept for the user's program. `bin/rana.ml` is the command line; `bin/tools.ml` has `fmt`, `doc` and `repl`; `bin/lsp.ml` is the language server.

## 2. Reading the source

The lexer works on bytes and produces tokens with positions (`Errors.pos`: a source and a byte offset). It knows the reserved words (`Lexer.keywords`), the invisible Unicode characters that may not appear in names, and string interpolation `\( )`, whose inside is lexed again as code.

The parser is a hand-written recursive descent parser. Two things make it different from a textbook parser:

1. Every item of a block ends with `,`. When an item does not end where it should, the parser looks for where the next item starts, so the error E0119 points at the missing `,` rather than at the next line.
2. The right side of a binding can be a type or a value (`f: Num -> Num,` and `f: \x. x,`). The parser decides by the rules of the specification, using the type names of all sources, which are collected from the tokens first (`Syntax.collect_types`).

## 3. Lowering to the core

`src/desugar.ml` turns the many surface forms into a few core forms (`src/core.ml`): lists become `Cons`/`Nil` applications, `|>` becomes an application, interpolation becomes `display` and the internal `#Text.concat`, `do` becomes a chain of `then` and `pure`, and type definitions become constructor functions and accessors. Names that the expansion introduces point at the prelude directly (`#prelude.Cons`), so a user binding named `Cons` cannot change what `[1 2]` means.

Some forms need types to expand, so the checker expands them: `case`, `#record(`, `#copy(` and destructuring bindings.

## 4. Checking types and producing code

`src/checker.ml` is the largest file. For each group of mutually recursive definitions it:

1. infers types with unification (Hindley-Milner with let-polymorphism, plus effect rows in the style of Koka);
2. records, for every use of a name with implementations per type (`inspect`, `+`, `map`), a placeholder; at the end of the group each placeholder is resolved to one implementation, or becomes a dictionary argument of the definition (`where a has inspect`);
3. expands `case` into applications of the value to its arms (section 5);
4. produces `Runtime.code` for each definition. The code refers to variables by position, not by name.

Types (`src/types.ml`) are graphs, not trees: instantiating a scheme shares the types it is applied to, so `f1: \x. f0 (f0 x)` and the like can have a type whose printed form doubles at each step. Every traversal that may meet such a type (occurs check, unification, free variables, copying, comparison, the fingerprint `type_sig` used to see whether instance selection has settled) visits each shared node once, keyed by physical identity (`Types.PH`). Printing stops after `Types.show_budget` nodes. Local names are looked up through `local_count` first, so a name no local binds (such as `Io.println`) does not walk the whole scope; this keeps a long `do` block close to linear.

Two kinds of decisions wait until the end of a definition, because they depend on types found later: the right side of `x <- e` in a `do` (`#dobind`: a `Result` there is the operation `Fail.from-result` in an `Eff do`), and the places where a value meets a written `(has ...)` type (`#coerce`, A61). A right side checked against an annotation with `(has ...)` is first marked by `coerce_sites` (the value of a lambda body, of a block, of each `case` arm, the elements of list and map literals, the lines of `do`); each mark records the inferred type of the value and a fresh type for the place, and `process_coercions` then compares them: where a `(has ...)` type meets another type the value is wrapped (`coerce`), with one placeholder per name of the `(has ...)` type, resolved like any other use of the name. A `(has ...)` value is an array of the value and its implementations, and each name gets an implementation for the `(has ...)` type that calls the one in the array (`has_type`).

Errors are raised as `Errors.Error (kind, message, position)` with a message from `Msg.p "E0xxx" "text"`. All texts are in `src/msg/messages.tsv`; see [12. Common changes](#12-common-changes).

## 5. The intermediate code

`Runtime.code` is a small lambda calculus:

```
type code =
  | Lit of lit                  (* a constant *)
  | Ref of int * int            (* a variable: (frames outward, slot) *)
  | Global of int               (* a top-level definition *)
  | Lam of int * code           (* a function of n arguments *)
  | Enter of code               (* a top-level body: start with an empty frame *)
  | Bind of code * code         (* one lazy binding; its right side is inside its own frame *)
  | BindN of code list * code   (* bindings that see each other (a { } block) *)
  | App of code * code list     (* application *)
  | Hole of hole                (* filled with the chosen implementation after checking *)
  | Guard of int * code         (* detects a value that needs itself through implementations *)
```

Variables are de Bruijn pairs: `Ref (1, 0)` is slot 0 of the frame one step out. A frame is the arguments of one `Lam`, or the bindings of one `Bind`/`BindN`.

There are no data constructors in the code. A value of a sum type is a function that takes one function per constructor (Scott encoding): `True` is `\t f. t`, `Some x` is `\none some. some x`, and `case m | None -> a | Some x -> b` is the application `m a (\x. b)`. A `case` whose arms are constructor patterns with only variables in them becomes exactly one such application; other `case` expressions try the arms in order, and each failure goes on to the next arm.

`RANA_DUMP_IR=Main` prints the code of the definitions whose names contain `Main` (section 10). For this program:

```
len: \xs. case xs
  | [] -> 0
  | [_ ..r] -> + 1 (len r),
double: \(x Num). { y: * x 2, + y 1, },
```

the code is

```
Main.len = (enter (\1. (r0.0 0 (\2. (+ @Num -> Num -> Num 1 (Main.len r0.1))))))
Main.double = (enter (\1. (+ @Num -> Num -> Num (* @Num -> Num -> Num r0.0 2) 1)))
```

`r0.0` is the list; it is applied to the result for `[]` (`0`) and to a function of the head and the rest. `+ @Num -> Num -> Num` is the implementation of `+` for `Num`, chosen during checking. In `double`, the binding `y` was used once, so the optimizer put `* x 2` in its place.

## 6. The optimizer

`src/optimize.ml` simplifies the code of each definition before evaluation, with rules that never change the result:

1. A binding whose name is not used is removed.
2. A binding whose right side is a variable or a constant, or that is used exactly once and not inside a function, is replaced by its right side.
3. `(f a) b` becomes `f a b`.
4. Holes are replaced by the chosen code.
5. A group of one binding is a plain binding.

Laziness is the reason for the restrictions: inlining a right side used inside a function could compute it many times instead of once. Very large definitions (long list literals) are left as they are. `RANA_NO_OPT=1` turns the optimizer off, to compare.

## 7. The evaluator

`src/runtime.ml` evaluates the code lazily (call-by-need). Every argument is a `thunk`:

```
and thunk = { mutable st : tstate }
and tstate = Delayed of code * env | Evaluating | Ind of thunk | Done of value
```

A thunk is evaluated at most once; `Evaluating` marks one in progress, so a value that needs itself stops with R0004 instead of looping forever.

The evaluator does not use the OCaml stack for the program's recursion. `ev` (evaluate code) and `ret` (return a value) push and pop frames on an array of their own (`stk`):

1. `KUpdate`: store the value in a thunk when it is known.
2. `KApply`: apply the value to more arguments (thunks).
3. `KArgs`: apply the value to more arguments that are still code. When the value is a constructor-built sum value and there is one argument per arm, only the chosen arm is evaluated, so the other arms never become thunks. This is what makes `case` cheap.
4. `KPrim`: evaluate the next strict argument of a built-in function.
5. `KGuard`: the end of the evaluation of an implementation that is being watched for self-reference.

Because the frames are on the heap, a deep non-tail recursion is limited only by memory. Tail calls push no frames, and a thunk evaluated in tail position becomes a forwarder (`Ind`) to the thunk below it, so loops through `case` arms run in constant space.

`ret` does not clear the frames it pops. Clearing each one costs a write barrier in the OCaml runtime; instead, the popped region above the stack top is cleared every 65536 steps (`clear_popped`), which also runs the memory limit check.

## 8. Built-in functions and the prelude

Built-in functions are OCaml functions with a name, a type written as text, a number of arguments and the positions of the arguments evaluated before the call (`Runtime.prim`): `src/prims.ml` (numbers, text, input/output), `src/coll.ml` (lists, maps, sets), `src/extern.ml` (regular expressions and wasm extensions). A built-in receives thunks and returns a value; returning `VTail th` continues by evaluating `th` in tail position.

`src/prelude.rncl` is Ranuncula code loaded before every program: `Maybe`, `Result`, `List` functions, `Fail`, implementations of `inspect` and `=` for the standard types. Names starting with `#` are internal. `rana doc --prelude` lists the prelude and then the built-in functions with their types.

When choosing where to put a new library function: a function that walks a whole list or text is much faster as a built-in; a function that builds a result lazily or takes functions as arguments is simpler in the prelude.

## 9. Effects and input/output

An `Eff` value describes a computation (`Runtime.io`): `IoPure`, `IoThen`, an action of `Io` (`IoAct`), an operation of another effect (`IoOp`), a handler (`IoHandle`) or a resumption. Nothing happens when such a value is built. `Prims.run_eff` runs one with an explicit list of frames: an operation looks for the innermost handler of its effect, and the handler's arm receives the arguments and a resumption, which can be used once. `src/io_exec.ml` runs the entry and performs the `Io` actions that reach it.

## 10. Debugging aids

1. `RANA_DUMP_IR=text rana file.rncl` prints the intermediate code of the global definitions whose names contain `text`, to standard error. Implementations are named `name @Type`.
2. `RANA_NO_OPT=1` turns off the optimizer (section 6).
3. `rana check file.rncl` prints every definition's type and the implementations it needs.
4. `Debug.trace "label" value` prints the label when `value` is evaluated.
5. `rana --max-memory 100M ...` makes runaway programs stop early.

## 11. Measuring performance

1. Wall-clock time: run a program a few times and keep the minimum; small differences are noise.
2. Instruction counts are steadier: `valgrind --tool=callgrind rana file.rncl` and then `callgrind_annotate callgrind.out.N` show where the time goes, by OCaml function. Functions named `caml_*` are the OCaml runtime: `caml_modify` is the write barrier, `do_some_marking` and `caml_oldify_*` are the garbage collector.
3. `OCAMLRUNPARAM=v=0x400 rana file.rncl` prints garbage collector statistics at the end. A large `top_heap_words` usually means that the program keeps unevaluated thunks alive (see section 15 of the [tutorial](tutorial.md)).

## 12. Common changes

1. **A new error message**: add a line `code<TAB>text<TAB>category` to `src/msg/messages.tsv` with the next free code of its range, call `Msg.p "code" "text"` with exactly that text, and run `python3 tools/gen_messages.py`, which checks the source against the table and regenerates `docs/errors.md`. Codes are never reused.
2. **A new built-in function**: add an entry to the table in `src/prims.ml` (or `src/coll.ml` for collections): name, type text, number of arguments, implementation. List the strict arguments so they are evaluated before the call.
3. **A new test**: a file in `tests/cases/` whose first line is `;; expect: value`, `;; error: CODE` or `;; out: line`. `dune test` runs all of them, together with the formatter, language server, command line and browser-independent tests.
4. **A change to the syntax**: the lexer, the parser, `src/fmt.ml` (the formatter must print what the parser reads), `src/highlight.ml`, and the tree-sitter grammar in the separate repository.
