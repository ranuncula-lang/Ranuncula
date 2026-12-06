// exitCode of run in the browser version (D49): success 0, check-stage error 2, runtime failure 3, io.exit n gives n (1 outside 0-255).
// The same tests for the native version are in tests/cli_test.ml
//   node browser/test/exit_codes.mjs DIST
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

const dist = resolve(process.argv[2] ?? "_build/browser-dist");
const { default: rana } = await import(pathToFileURL(resolve(dist, "rana.js")).href);
let fails = 0, total = 0;
const TEST_CASES = [
  ["all passed gives 0", '#ns(main t : test.eq "a" 1 1 , main : 0)', 0],
  ["no tests gives 0", '#ns(main main : 0)', 0],
  ["a failed test gives 1", '#ns(main t : test.eq "b" 1 2 , u : test.eq "a" 1 1 , main : 0)', 1],
  ["a check error gives 2", '#ns(main t : test.eq "c" 1 "a" , main : 0)', 2],
  ["a runtime failure during evaluation gives 3", '#ns(main x : + x 1 , t : test.eq "d" x 1 , main : 0)', 3],
  ["both a failure and a runtime failure give 3", '#ns(main x : + x 1 , a : test.eq "b" 1 2 , t : test.eq "d" x 1 , main : 0)', 3],
];
for (const [name, src, want] of [
  ["normal exit", "#ns(main main : 1)", 0],
  ["a syntax error gives 2", "#ns(main main : (1)", 2],
  ["a type error gives 2", '#ns(main main : + 1 "a")', 2],
  ["a non-exhaustive #case gives 2", "#ns(main main : #case(some 1 (none , 0)))", 2],
  ["an unreadable extension module gives 2", '#ns(main #extern(f (-> Num Num) "no_such.wasm" "f") , main : f 1)', 2],
  ["a runtime failure (a value that needs its own result) gives 3", "#ns(main x : + x 1 , main : x)", 3],
  ["io.exit 5 gives 5", "#ns(main main : io.exit 5)", 5],
  ["io.exit 300 gives 1", "#ns(main main : io.exit 300)", 1],
]) {
  total++;
  const r = rana.run(src);
  const ok = r.exitCode === want;
  if (!ok) fails++;
  console.log(`${ok ? "ok  " : "FAIL"} ${name} (exitCode ${r.exitCode})`);
}
// exitCode of running tests (D57): all passed (including no tests) 0, failure 1, check error 2, runtime failure during evaluation 3
for (const [name, src, want] of TEST_CASES) {
  total++;
  const r = rana.test(src);
  const ok = r.exitCode === want;
  if (!ok) fails++;
  console.log(`${ok ? "ok  " : "FAIL"} test: ${name} (exitCode ${r.exitCode})`);
}
console.log(`exit codes: ${total - fails}/${total} passed`);
if (fails) process.exit(1);
