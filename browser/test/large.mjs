// 大きな入力の試験 (ブラウザ版、Node.js): 入力の大きさに比例してスタックを使わないこと。
// ネイティブ版の同じ試験は tests/large_test.ml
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

// 1. playground の報告の形: 1 行に束縛 1 つとコメント。10 万行
let src = "#ns(main\n" + range(n, (i) => `  f${i} : \\ _ , + %1 1 , ;; 注釈 😀\n`).join("") + "  main : f0 1\n)\n";
let [r, t] = time(() => rana.tokenize(src));
report("tokenize 10 万行", r.length === 10 * n + 8, `${r.length} トークン、${t}`);
[r, t] = time(() => rana.check(src));
report("check 10 万行", !r.thrown && errs(r).length === 0, r.thrown ?? t);
[r, t] = time(() => rana.run(src));
report("run 10 万行", r.value === "2", r.thrown ?? `${r.value}、${t}`);

// 2. 10 万要素の #list と #array
const xs = range(n, String).join(" ");
src = `#ns(main\n  xs : #list(${xs}) ,\n  ys : #array(${xs}) ,\n  sum : \\ #(l (List Num)) #(k Num) , strict k (#case(l (nil , k) (cons x r , sum r (+ k x)))) ,\n  main : #list((sum xs 0) (array.length ys))\n)\n`;
// (この試験はスタックを確かめる。20 万要素を持つ値は既定の上限 256MB を超えるので、上限を 1GB にする)
[r, t] = time(() => rana.run(src, { maxMemoryBytes: 1024 * 1024 * 1024 }));
report("#list と #array の 10 万要素", r.value === "#list(4999950000 100000)", r.thrown ?? `${r.value ?? errs(r)}、${t}`);

// 3. 2 万個の名前空間
src = "#ns(main\n" + range(20000, (i) => `  #ns(n${i} v : ${i}) ,\n`).join("") + "  main : n19999.v\n)\n";
[r, t] = time(() => rana.run(src));
report("名前空間 2 万個", r.value === "19999", r.thrown ?? `${r.value ?? errs(r)}、${t}`);

// 4. 10 万文字の文字列リテラル
src = `#ns(main\n  main : text.length "${"あ".repeat(n)}"\n)\n`;
[r, t] = time(() => rana.run(src));
report("10 万文字の文字列", r.value === "100000", r.thrown ?? `${r.value ?? errs(r)}、${t}`);

// 5. 入れ子の深さは処理系の限界: スタックが溢れたら診断にする (例外を投げない)。その後も使える
const limited = (r) => !r.thrown && (errs(r).length === 0 || errs(r)[0].includes("[E0601]"));
src = `#ns(main\n  inc : \\ #(x Num) , + x 1 ,\n  main : #pipe(0 ${"inc ".repeat(n)})\n)\n`;
[r, t] = time(() => rana.check(src));
report("長さ 10 万の #pipe は限界の診断", limited(r), r.thrown ?? errs(r)[0] ?? "検査できた");
src = `#ns(main\n  main : ${"(+ 1 ".repeat(n)}0${")".repeat(n)}\n)\n`;
[r, t] = time(() => rana.run(src));
report("入れ子 10 万段の括弧は限界の診断", limited(r) && r.exitCode === 2, r.thrown ?? errs(r)[0] ?? "検査できた");
[r, t] = time(() => rana.run("#ns(main\n  main : 1\n)\n"));
report("限界の後も使える", r.value === "1", r.thrown ?? String(r.value));

// 6. 100 万要素のリスト (D46): list.* はリストの長さに比例してスタックを使わない。
//    list.iterate と list.take で作る無限のリストも動く (100 万要素を持つ値があるので、上限を 1GB にする)
for (const [name, e, want] of [
  ["list.length", "list.length xs", "1000000"],
  ["list.map", "list.length (list.map (\\ Num , + %1 1) xs)", "1000000"],
  ["list.fold", "list.fold (\\ Num Num , + %1 %2) 0 xs", "500000500000"],
  ["list.sum", "list.sum xs", "500000500000"],
  ["list.reverse", "list.length (list.reverse xs)", "1000000"],
  ["list.sort", "list.head (list.sort (list.reverse xs))", "some 1"],
  ["list.fold-right", "list.length (list.fold-right (\\ Num (List Num) , cons %1 %2) nil xs)", "1000000"],
  ["list.iterate と list.take", "list.sum (list.take 1000000 (list.iterate (\\ Num , + %1 1) 1))", "500000500000"],
]) {
  src = `#ns(main\n  xs : list.range 1 1000000 ,\n  main : ${e}\n)\n`;
  [r, t] = time(() => rana.run(src, { maxMemoryBytes: 1024 * 1024 * 1024 }));
  report(`100 万要素の ${name}`, r.value === want, r.thrown ?? `${r.value ?? errs(r)}、${t}`);
}

console.log(fails ? `大きな入力: ${fails} 件失敗` : "大きな入力: すべて成功");
process.exit(fails ? 1 : 0);
