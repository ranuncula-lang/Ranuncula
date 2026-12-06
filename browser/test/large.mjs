// Large-input tests (browser version, Node.js): stack use must not grow with the size of the input.
// The same tests for the native version are in tests/large_test.ml
//   node browser/test/large.mjs DIST
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

const dist = resolve(process.argv[2] ?? "_build/browser-dist");
const { default: rana } = await import(pathToFileURL(resolve(dist, "rana.js")).href);
let fails = 0;
const report = (name, ok, detail) => {
  if (!ok) fails++;
  console.log(`${ok ? "ok  " : "FAIL"} ${name} (${detail})`);
};
const time = (f) => {
  const t = performance.now();
  try {
    return [f(), `${(performance.now() - t).toFixed(0)}ms`];
  } catch (e) {
    return [{ thrown: String(e) }, `${(performance.now() - t).toFixed(0)}ms`];
  }
};
const errs = (r) => (r.diagnostics ?? []).filter((d) => d.severity === "error").map((d) => d.message);
const n = 100000;
const range = (k, f) => Array.from({ length: k }, (_, i) => f(i));

// 1. The shape of the playground report: one binding and a comment per line. 100,000 lines
let src = "#ns(main\n" + range(n, (i) => `  f${i} : \\ _ , + %1 1 , ;; note 😀\n`).join("") + "  main : f0 1\n)\n";
let [r, t] = time(() => rana.tokenize(src));
report("tokenize 100,000 lines", r.length === 10 * n + 8, `${r.length} tokens, ${t}`);
[r, t] = time(() => rana.check(src));
report("check 100,000 lines", !r.thrown && errs(r).length === 0, r.thrown ?? t);
[r, t] = time(() => rana.run(src));
report("run 100,000 lines", r.value === "2", r.thrown ?? `${r.value}, ${t}`);

// 2. #list and #array with 100,000 elements
const xs = range(n, String).join(" ");
src = `#ns(main\n  xs : #list(${xs}) ,\n  ys : #array(${xs}) ,\n  sum : \\ #(l (List Num)) #(k Num) , strict k (#case(l (nil , k) (cons x r , sum r (+ k x)))) ,\n  main : #list((sum xs 0) (array.length ys))\n)\n`;
// (This test checks the stack. A value with 200,000 elements exceeds the default 256MB limit, so the limit is set to 1GB)
[r, t] = time(() => rana.run(src, { maxMemoryBytes: 1024 * 1024 * 1024 }));
report("#list and #array with 100,000 elements", r.value === "#list(4999950000 100000)", r.thrown ?? `${r.value ?? errs(r)}, ${t}`);

// 3. 20,000 namespaces
src = "#ns(main\n" + range(20000, (i) => `  #ns(n${i} v : ${i}) ,\n`).join("") + "  main : n19999.v\n)\n";
[r, t] = time(() => rana.run(src));
report("20,000 namespaces", r.value === "19999", r.thrown ?? `${r.value ?? errs(r)}, ${t}`);

// 4. A string literal of 100,000 characters
src = `#ns(main\n  main : text.length "${"あ".repeat(n)}"\n)\n`;
[r, t] = time(() => rana.run(src));
report("a string of 100,000 characters", r.value === "100000", r.thrown ?? `${r.value ?? errs(r)}, ${t}`);

// 5. The nesting depth is an implementation limit: a stack overflow becomes a diagnostic (no exception is thrown). The instance is still usable afterwards
const limited = (r) => !r.thrown && (errs(r).length === 0 || errs(r)[0].includes("[E0601]"));
src = `#ns(main\n  inc : \\ #(x Num) , + x 1 ,\n  main : #pipe(0 ${"inc ".repeat(n)})\n)\n`;
[r, t] = time(() => rana.check(src));
report("a #pipe of length 100,000 gives the limit diagnostic", limited(r), r.thrown ?? errs(r)[0] ?? "checked without error");
src = `#ns(main\n  main : ${"(+ 1 ".repeat(n)}0${")".repeat(n)}\n)\n`;
[r, t] = time(() => rana.run(src));
report("parentheses nested 100,000 deep give the limit diagnostic", limited(r) && r.exitCode === 2, r.thrown ?? errs(r)[0] ?? "checked without error");
[r, t] = time(() => rana.run("#ns(main\n  main : 1\n)\n"));
report("usable after hitting the limit", r.value === "1", r.thrown ?? String(r.value));

// 6. Lists with 1,000,000 elements (D46): list.* does not use stack in proportion to the list length.
//    Infinite lists built with list.iterate and list.take also work (a value has 1,000,000 elements, so the limit is set to 1GB)
for (const [name, e, want] of [
  ["list.length", "list.length xs", "1000000"],
  ["list.map", "list.length (list.map (\\ Num , + %1 1) xs)", "1000000"],
  ["list.fold", "list.fold (\\ Num Num , + %1 %2) 0 xs", "500000500000"],
  ["list.sum", "list.sum xs", "500000500000"],
  ["list.reverse", "list.length (list.reverse xs)", "1000000"],
  ["list.sort", "list.head (list.sort (list.reverse xs))", "some 1"],
  ["list.fold-right", "list.length (list.fold-right (\\ Num (List Num) , cons %1 %2) nil xs)", "1000000"],
  ["list.iterate and list.take", "list.sum (list.take 1000000 (list.iterate (\\ Num , + %1 1) 1))", "500000500000"],
]) {
  src = `#ns(main\n  xs : list.range 1 1000000 ,\n  main : ${e}\n)\n`;
  [r, t] = time(() => rana.run(src, { maxMemoryBytes: 1024 * 1024 * 1024 }));
  report(`${name} with 1,000,000 elements`, r.value === want, r.thrown ?? `${r.value ?? errs(r)}, ${t}`);
}

console.log(fails ? `large inputs: ${fails} failed` : "large inputs: all passed");
process.exit(fails ? 1 : 0);
