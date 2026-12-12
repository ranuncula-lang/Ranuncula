# Learning Ranuncula 0.6

This tutorial walks through Ranuncula 0.6 with small complete programs. Every program here runs as shown with this version of Rana; the output is under each program. The full definition of the language is [the 0.6 specification](ranuncula-0.6-spec.typ) and [the reference](reference.typ); this text only shows how the pieces are used.

1. [Running a program](#1-running-a-program)
2. [Values and names](#2-values-and-names)
3. [Functions](#3-functions)
4. [Lists and pipelines](#4-lists-and-pipelines)
5. [case and patterns](#5-case-and-patterns)
6. [Your own types](#6-your-own-types)
7. [Maybe, Result and do](#7-maybe-result-and-do)
8. [Input and output](#8-input-and-output)
9. [Failure as an effect](#9-failure-as-an-effect)
10. [Your own effects](#10-your-own-effects)
11. [Namespaces and implementations per type](#11-namespaces-and-implementations-per-type)
12. [Tests](#12-tests)
13. [Reading error messages](#13-reading-error-messages)
14. [Writing fast programs](#14-writing-fast-programs)

## 1. Running a program

A program is a set of `.rncl` files. The smallest program names its entry in `project { }` and defines it:

```
project { entry: Main.main, },

main: "hello",
```

Save it as `hello.rncl` and run it:

```bash
rana hello.rncl
```

```
"hello"
```

The entry's value is printed in its `inspect` form, which is why the text has quotes. Programs that print, read input or touch files have an entry of type `Io`; see [8. Input and output](#8-input-and-output).

Other ways to run code:

- `rana -e '+ 1 2'` evaluates one expression.
- `rana repl` starts an interactive session.
- `rana check hello.rncl` checks the program and prints the type of every definition without running it.
- `rana fmt hello.rncl` prints the program in the standard layout.

Two rules of the syntax come up in every program:

1. Every item of a block ends with `,`, also the last one. Line breaks and indentation have no meaning.
2. A comment starts with `;` and runs to the end of the line.

## 2. Values and names

```
project { entry: Main.main, },

greeting: "hello",
answer: + 40 2,
main: [answer (* answer 2)],
```

```
[42 84]
```

1. `name: expression,` binds a name. The bindings of a file can be in any order, and a name can be used before its binding.
2. A function goes before its arguments: `+ 40 2`, not `40 + 2`. There are no infix operators except `|>` and `>>` (section 4).
3. Numbers (`Num`) are exact: `/ 1 3` is one third, not 0.333…, and integers have no size limit. `Float` numbers are written with `f` (`1.5f`).
4. Text is written in double quotes. `"\(expression)"` puts the `display` form of a value into the text: `"x is \(+ 1 2)"` is `"x is 3"`.

Names may contain `-` and end with `?` or `!`: `read-line`, `empty?`.

## 3. Functions

```
project { entry: Main.main, },

square: \x. * x x,
add: \x y. + x y,
inc: add 1,
area: \(w Num) (h Num). * w h,
main: [(square 7) (inc 41) (area 3 4) (square (inc 2))],
```

```
[49 42 12 9]
```

1. `\x. body` is a function of one argument; `\x y. body` takes two.
2. Giving fewer arguments makes a new function: `add 1` waits for the second number.
3. `(w Num)` gives the type of a parameter. Types are usually inferred, so this is optional.
4. Arguments that are themselves applications need parentheses: `square (inc 2)`.

`rana check` shows the inferred types:

```
Main.square: a -> a   ;; required implementations: *: a -> a -> a
Main.add: a -> a -> a   ;; required implementations: +: a -> a -> a
Main.inc: Num -> Num
Main.area: Num -> Num -> Num
Main.main: List Num
```

`square` works for any type that has `*` (both `Num` and `Float` do). A type annotation is a binding whose right side is a type, written before the definition:

```
fact: Num -> Num,
fact: \n. case n
  | 0 -> 1
  | n -> * n (fact (- n 1)),
```

## 4. Lists and pipelines

```
project { entry: Main.main, },

xs: [3 1 4 1 5 9 2 6],
main: [
  (List.sort xs)
  (map (\x. * x 10) xs)
  (List.filter (\x. > x 3) xs)
  [1 ..= 5]
  [1 .. 5]
],
```

```
[[1 1 2 3 4 5 6 9] [30 10 40 10 50 90 20 60] [4 5 9 6] [1 2 3 4 5] [1 2 3 4]]
```

1. Elements are separated by spaces, not commas. All elements have the same type.
2. `[a ..= b]` counts from `a` to `b`; `[a .. b]` stops before `b`.
3. `map` and `fold` work on lists and other collections (`Array`, `Maybe`, `Map`...). The functions for lists are in the namespace `List` (`List.filter`, `List.sort`, `List.length`); `rana doc --prelude` lists them with their types.

`x |> f` is `f x`, so a chain of steps reads from left to right:

```
project { entry: Main.main, },

total: xs |> List.filter (\x. = 0 (mod x 2)) |> map (\x. * x x) |> fold + 0,
xs: [1 ..= 10],
main: total,
```

```
220
```

`f >> g` is the function that applies `f` and then `g`.

## 5. case and patterns

```
project { entry: Main.main, },

describe: \n. case n
  | 0 -> "zero"
  | 1 | 2 -> "small"
  | n if (< n 0) -> "negative"
  | _ -> "large",

length: \xs. case xs
  | [] -> 0
  | [_ ..rest] -> + 1 (length rest),

main: [(describe 0) (describe 2) (describe -5) (describe 10) (inspect (length [7 8 9]))],
```

```
["zero" "small" "negative" "large" "3"]
```

1. The arms are tried from top to bottom; the first that matches is used.
2. `| 1 | 2 ->` matches either pattern. `| n if condition ->` adds a guard.
3. `_` matches anything and binds nothing; a lower-case name matches anything and binds it.
4. List patterns: `[]`, `[x]`, `[x y]`, `[x ..rest]`, and from the back `[..init last]`.
5. Rana checks that every possible value is handled. A `case` over numbers needs a last arm like `| _ ->`.
6. There is no `if` expression. To choose between two values, use `case` on a `Bool`: `case (< x 0) | True -> a | False -> b`.
7. A `case` inside an arm of another `case` is written in parentheses.

## 6. Your own types

```
project { entry: Main.main, },

type Shape:
  | Circle Num
  | Rect Num Num
  derive = inspect,

area: Shape -> Num,
area: \s. case s
  | Circle r -> * 3 (* r r)
  | Rect w h -> * w h,

type User: | User (name Text) (age Num) derive = inspect,

rei: #record(User (name "rei") (age 20)),
older: #copy(User rei (age 21)),

main: [(inspect (area (Circle 1))) (inspect (area (Rect 2 5))) (User.name older) (inspect (User.age older)) (inspect (Rect 1 2))],
```

```
["3" "10" "rei" "21" "Rect 1 2"]
```

1. `type Name: | Ctor fields | Ctor fields,` defines a sum type. Every constructor has `|` in front, also the first one.
2. `derive = inspect` creates `=` (equality) and `inspect` (printing) for the type. `derive` can also create `display` and `<`.
3. Fields can have names: `(name Text)`. A named field that every constructor has gets an accessor, `User.name`.
4. `#record(User (name "rei") (age 20))` builds a value with named fields; `#copy(User rei (age 21))` copies one and changes some fields.
5. The only tuple type is `Pair a b`.

## 7. Maybe, Result and do

A function that can have no answer returns `Maybe`; one that can fail with a reason returns `Result`:

```
project { entry: Main.main, },

safe-div: Num -> Num -> Maybe Num,
safe-div: \a b. case b
  | 0 -> None
  | _ -> Some (/ a b),

parse-sum: Text -> Text -> Result Error Num,
parse-sum: \a b. do {
  x <- Text.to-num a,
  y <- Text.to-num b,
  pure (+ x y),
},

main: [
  (inspect (safe-div 10 4))
  (inspect (safe-div 1 0))
  (inspect (parse-sum "1" "2"))
  (inspect (parse-sum "1" "two"))
],
```

```
["Some 2.5" "None" "Ok 3" "Err InvalidNumber"]
```

1. `do { }` runs its lines in order. `x <- e,` takes the result of `e`; if `e` is `Err` (or `None` for `Maybe`), the whole `do` stops with it.
2. `x: e,` inside `do` is an ordinary binding. The last line is the value of the `do`.
3. `pure v` is a successful result.
4. `do` also works for lists and for effects (next sections). The type annotation of `parse-sum` tells Rana that this `do` is a `Result`; without it, a `do` is taken to be an effect computation.

## 8. Input and output

```
project { entry: Main.main, },

main: do {
  Io.println "What is your name?",
  line <- Io.read-line,
  name: Maybe.get-or "stranger" line,
  Io.println "Hello, \(name)! Your name has \(Text.length name) characters.",
},
```

```bash
echo Rei | rana hello-name.rncl
```

```
What is your name?
Hello, Rei! Your name has 3 characters.
```

1. `Io.println "text"` does not print anything when it is evaluated. It is a value of type `Eff {Io} Unit`: a description of something to do. The description is carried out when it reaches the entry.
2. A `do` joins such computations. The type of `main` here is `Eff {Io} Unit` (also written `Io Unit`).
3. `Io.read-line` gives `None` at the end of input, so the program decides what to do then.
4. Lengths of text count characters as people see them: a flag emoji is one character.

## 9. Failure as an effect

`Eff {Io (Fail Error)} Num` is a computation that can do input and output (`Io`), can fail with an `Error` (`Fail Error`) and gives a `Num`:

```
project { entry: Main.main, },

read-number: Eff {Io (Fail Error)} Num,
read-number: do {
  line <- Io.read-line,
  s <- Fail.from-maybe (IoError "no input") line,
  n <- Text.to-num s,
  pure n,
},

main: do {
  n <- Fail.catch (\e. 0) read-number,
  Io.println "twice \(n) is \(* 2 n)",
},
```

With the input `21` it prints `twice 21 is 42`; with `abc` it prints `twice 0 is 0`.

1. In an effect `do`, `<-` on a `Result` turns `Err e` into the operation `Fail.fail e`.
2. `Fail.from-maybe err m` fails with `err` when `m` is `None`.
3. `Fail.catch handler computation` handles the failure, so `Fail Error` is no longer in the type of `main`.
4. The entry may only have `Io` left. If another effect can reach it, the check reports E0540.
5. Functions that read files or the environment fail with `Fail Error`, so they combine with `Fail.catch` and `Fail.to-result` in the same way.

## 10. Your own effects

An effect is a set of operations whose meaning is given by a handler:

```
project { entry: Main.main, },

effect Ask a { ask: Unit -> a, },

greet: do {
  name <- Ask.ask Unit,
  pure "hello, \(name)",
},

main: do {
  a: Eff.run (handle greet
    | Ask.ask _ -> resume "rei"),
  b: Eff.run (handle greet
    | Ask.ask _ -> resume "mai"),
  Io.println a,
  Io.println b,
},
```

```
hello, rei
hello, mai
```

1. `effect Ask a { ask: Unit -> a, }` declares the operation `Ask.ask`.
2. `handle computation | Effect.op patterns -> body` runs the computation; when it performs `Ask.ask`, the arm runs.
3. `resume v` continues the computation with `v` as the result of the operation. An arm that does not call `resume` ends the computation with the arm's value.
4. `Eff.run` takes the result of a computation that has no effects left.
5. The same `greet` gives different results under different handlers. This is how tests can replace input and output: `Test.run-io` runs a computation with given input lines and collects what it prints.

## 11. Namespaces and implementations per type

```
project { entry: Main.main, },

Geo: {
  type Point: | Point Num Num,

  inspect @Point: \(Point x y). "(\(x), \(y))",

  dist2: Point -> Point -> Num,
  dist2: \(Point a b) (Point c d). + (_sq (- a c)) (_sq (- b d)),

  _sq: \x. * x x,
},

main: [(inspect (Geo.Point 1 2)) (inspect (Geo.dist2 (Geo.Point 0 0) (Geo.Point 3 4)))],
```

```
["(1, 2)" "25"]
```

1. `Name: { ... },` is a namespace. Outside it, its names are written `Geo.dist2`. Names starting with `_` are private to the namespace.
2. Bindings directly in a file, outside any namespace, belong to `Main`.
3. `inspect @Point: ...` is the implementation of `inspect` for `Point`. Names like `inspect`, `display`, `=`, `<`, `+` and `map` have one implementation per type, chosen from the types at each use.
4. `\(Point x y).` takes the argument apart with a pattern. This only works when the type has one constructor.

The files of a program can be split freely: `rana` with a folder reads every `.rncl` file in it.

## 12. Tests

```
project { entry: Main.main, },

fact: Num -> Num,
fact: \n. case n
  | 0 -> 1
  | n -> * n (fact (- n 1)),

fact-5: Test.eq "fact 5 is 120" (fact 5) 120,
fact-0: Test.check "fact 0 is 1" (= (fact 0) 1),

main: fact 20,
```

```bash
rana test facts.rncl
```

```
ok   Main.fact-5
ok   Main.fact-0
;; tests: 2, passed: 2
```

1. Every definition of type `Test` is a test. `Test.eq name actual expected` compares two values; `Test.check name bool` checks a condition.
2. `rana test` exits with 1 when a test fails and with 3 when a test stops with a runtime error. The other tests still run.

## 13. Reading error messages

Errors have the form `file:line:col: kind [code]: text`, followed by the line and a `^` under the position. The code is listed with its text in [errors.md](errors.md). Some messages that beginners meet often:

1. `expected `,` here (every item of a block, including the last one, ends with `,`)` (E0119): add the `,` at the end of the item.
2. `` `+` is written before its arguments: `+ a b`, not `a + b` `` (E0550): Rana writes the function first.
3. `the elements of a list must have the same type` (E0548): a list holds one type of value. To keep two kinds of values together, define a sum type or use `Pair`.
4. `` `f` takes 1 argument, but 2 are given `` (E0547): an argument too many, or two arguments that should be one application in parentheses (`f (g x)` instead of `f g x`).
5. `` `case` does not handle the case `B` `` (E0497): add an arm for `B`, or a last arm `| _ ->`.
6. `` `inspect` has no implementation for the type `Eff ...` `` (E0552): an effect computation is not its result. Take the result with `<-` inside a `do`.
7. Words from other languages such as `let`, `return` or `true` give a hint about what to write instead (E0546).
8. `` the name `fatc` is not defined (did you mean `fact`?) `` (E0553): a misspelled name; the suggestion is the closest defined name.
9. `` `inspect` has no implementation for the function type `Num -> Num` `` (E0554): an argument is missing, so the value is still a function.

## 14. Writing fast programs

Rana evaluates lazily: an argument is computed when it is first needed, and only once. This makes infinite lists like `List.iterate` possible, but it also means that a loop that only builds up an unevaluated sum keeps every step in memory. Some habits:

1. In a loop with an accumulator, evaluate the accumulator in each step with `strict acc next`: `strict a b` evaluates `a` and then gives `b`.

   ```
   sum-to: \n acc. strict acc (case n
     | 0 -> acc
     | _ -> sum-to (- n 1) (+ acc n)),
   ```

2. `strict` evaluates a value only as far as its outermost constructor. When the accumulator is a record, a list or another constructor whose fields keep growing, use `strict-deep`: it evaluates the whole value, including the fields inside constructors, and gives it back. It does not evaluate the bodies of functions.

   ```
   type P: | P Num Num,
   step: \n p. strict (strict-deep p) (case n
     | 0 -> p
     | _ -> case p | P x y -> step (- n 1) (P (+ x y) (- y 1))),
   ```

   `strict-deep` never finishes on data without an end, such as `List.iterate (+ 1) 0`, or on a value made by referring to itself, such as `ones: Cons 1 ones`: use it only on values that you know are finite.
3. Prefer the library functions (`fold`, `List.sum`, `List.length`, `List.sort`, `map`, `List.filter`) to hand-written recursion: many of them are built into Rana.
4. A recursive call in the last position of a function (or of a `case` arm) does not use stack.
5. `case` with constructor patterns such as `| [] ->` and `| [x ..rest] ->` inspects the value once, however many arms there are.
6. `rana check` shows when a function takes an implementation as a hidden argument (`;; required implementations`). Giving the function a type annotation with concrete types removes that cost.
