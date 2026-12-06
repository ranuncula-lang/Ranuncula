// ブラウザ版の run の exitCode (D49): 正常 0、検査の段階のエラー 2、実行時の失敗 3、io.exit n は n (0〜255 の外は 1)。
// ネイティブ版の同じ試験は tests/cli_test.ml
//   node browser/test/exit_codes.mjs DIST
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

const dist = resolve(process.argv[2] ?? "_build/browser-dist");
const { default: rana } = await import(pathToFileURL(resolve(dist, "rana.js")).href);
let fails = 0, total = 0;
const TEST_CASES = [
  ["すべて成功は 0", "#ns(main t : test.eq "a" 1 1 , main : 0)", 0],
  ["テストがないのは 0", "#ns(main main : 0)", 0],
  ["失敗したテストがあれば 1", "#ns(main t : test.eq "b" 1 2 , u : test.eq "a" 1 1 , main : 0)", 1],
  ["検査のエラーは 2", '#ns(main t : test.eq "c" 1 "a" , main : 0)', 2],
  ["評価の途中の実行時の失敗は 3", "#ns(main x : + x 1 , t : test.eq "d" x 1 , main : 0)", 3],
  ["失敗と実行時の失敗の両方は 3", "#ns(main x : + x 1 , a : test.eq "b" 1 2 , t : test.eq "d" x 1 , main : 0)", 3],
];
for (const [name, src, want] of [
  ["正常に終わる", "#ns(main main : 1)", 0],
  ["構文エラーは 2", "#ns(main main : (1)", 2],
  ["型エラーは 2", '#ns(main main : + 1 "a")', 2],
  ["#case の漏れは 2", "#ns(main main : #case(some 1 (none , 0)))", 2],
  ["拡張のモジュールが読めないのは 2", '#ns(main #extern(f (-> Int Int) "no_such.wasm" "f") , main : f 1)', 2],
  ["実行時の失敗 (自分自身の結果が要る値) は 3", "#ns(main x : + x 1 , main : x)", 3],
  ["io.exit 5 は 5", "#ns(main main : io.exit 5)", 5],
  ["io.exit 300 は 1", "#ns(main main : io.exit 300)", 1],
]) {
  total++;
  const r = rana.run(src);
  const ok = r.exitCode === want;
  if (!ok) fails++;
  console.log(`${ok ? "ok  " : "FAIL"} ${name} (exitCode ${r.exitCode})`);
}
// テストの実行の exitCode (D57): すべて成功 (テストがない場合を含む) 0、失敗 1、検査のエラー 2、評価の途中の実行時の失敗 3
for (const [name, src, want] of TEST_CASES) {
  total++;
  const r = rana.test(src);
  const ok = r.exitCode === want;
  if (!ok) fails++;
  console.log(`${ok ? "ok  " : "FAIL"} test: ${name} (exitCode ${r.exitCode})`);
}
console.log(`終了コード: ${total - fails}/${total} passed`);
if (fails) process.exit(1);
