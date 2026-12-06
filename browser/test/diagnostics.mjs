// ブラウザ版の診断の取り決め (0.27、D65): 診断は severity、message、from、to と、番号の code を持つ。
// 文面は英語だけ (0.27.1)。
//   node browser/test/diagnostics.mjs DIST
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

const dist = resolve(process.argv[2] ?? "_build/browser-dist");
const { default: rana } = await import(pathToFileURL(resolve(dist, "rana.js")).href);
let fails = 0, total = 0;
const check = (name, ok, got) => {
  total++;
  if (!ok) fails++;
  console.log(`${ok ? "ok  " : "FAIL"} ${name}${ok ? "" : ` (${JSON.stringify(got)})`}`);
};
const keys = (d) => Object.keys(d).sort().join(",");
const bad = "not : \\ Bool , %1 ,\nmain : nothing";

let r = rana.run(bad);
let e = r.diagnostics.find((d) => d.severity === "error"), w = r.diagnostics.find((d) => d.severity === "warning");
check("診断の項目は code、from、message、severity、to", keys(e) === "code,from,message,severity,to" && keys(w) === keys(e), [keys(e), keys(w)]);
check("文面は英語", e.code === "E0447" && e.message === "type error [E0447]: the name `nothing` is not defined", e);
check("警告の番号", w.code === "W0004" && w.message.startsWith("warning [W0004]: the name `not`"), w);
r = rana.check(bad);
check("check の診断", r.diagnostics.find((d) => d.severity === "error").message.startsWith("type error [E0447]"), r);
r = rana.test('t : test.eq "a" 1 2 , main : 0');
check("test の失敗の理由", r.results[0].message === "a: actual 1, expected 2", r.results);
r = rana.run("x : + x 1 , main : x");
e = r.diagnostics.find((d) => d.severity === "error");
check("実行時の失敗の番号", r.exitCode === 3 && e.code === "R0004" && e.message.startsWith("runtime error [R0004]"), e);
r = rana.run("main : 1", { lang: "ja" });
check("lang は受け取らない (文面は英語だけ)", r.value === "1", r);
r = rana.check("main : \uD800");
e = r.diagnostics[0];
check("対になっていないサロゲートの番号", e.code === "E0607" && e.from === 7, e);
r = rana.check(`main : ${"(+ 1 ".repeat(100000)}0${")".repeat(100000)}`);
e = r.diagnostics[0];
check("入れ子の限界の番号", e.code === "E0601" && e.message.startsWith("syntax error [E0601]: implementation limit"), e);
console.log(`診断: ${total - fails}/${total} passed`);
if (fails) process.exit(1);
