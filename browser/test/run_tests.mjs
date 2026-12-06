// ブラウザ版 (build.sh の出力) を Node.js で動かし、tests/cases の試験を流す。
//   node browser/test/run_tests.mjs <build.sh の出力先> <tests/cases>
// 指示の行の読み方は tests/run_tests.ml と同じ。;; error: と ;; warning: の番号 (E0402 など) は診断の code と比べる。
// ;; lang: ja の試験は lang: "ja" で動かす。ブラウザ版で意味を持たない試験は、
// browser/test/browser_cases.mjs の表で、除くか期待する結果を変える。
import { readFileSync, readdirSync, statSync, existsSync } from "node:fs";
import { join, resolve } from "node:path";
import { pathToFileURL } from "node:url";
import { overrides } from "./browser_cases.mjs";

const [dist, casesDir] = process.argv.slice(2).map((p) => resolve(p));
const { default: rana, __testing } = await import(pathToFileURL(join(dist, "rana.js")).href);

// #extern のモジュール (wasm_modules) を、ファイルの代わりに与える
const mods = join(casesDir, "wasm_modules");
for (const f of readdirSync(mods)) __testing.provide(`./wasm_modules/${f}`, new Uint8Array(readFileSync(join(mods, f))));

// main.rncl だけを持つフォルダ (#project の spec の試験など) は、1つのソースの試験として流す
const dirs = readdirSync(casesDir).filter((f) => existsSync(join(casesDir, f, "main.rncl"))).sort();
const single = dirs.filter((d) => readdirSync(join(casesDir, d)).length === 1);
const files = readdirSync(casesDir).filter((f) => f.endsWith(".rncl")).concat(single.map((d) => `${d}/main.rncl`)).sort();

let passed = 0, failed = 0, skipped = [];
for (const d of dirs) if (!single.includes(d)) skipped.push([d, "プロジェクト (複数のソース) の試験。ブラウザ版は1つのソースだけを受け取る"]);

const strip = (l) => (l.startsWith(";;; ") ? l.slice(1) : l);
for (const f of files) {
  const ov = overrides[f] ?? {};
  if (ov.skip) { skipped.push([f, ov.skip]); continue; }
  // source: ソースを書き換える関数 (UTF-8 として正しくないバイトの試験を、対になっていないサロゲートの試験にする)
  const raw = readFileSync(join(casesDir, f), "utf8");
  const text = ov.source ? ov.source(raw) : raw;
  // 先頭の BOM (いくつあっても) は指示を読むときだけ除く (N45 の試験のため)
  const rawLines = text.replace(/^\uFEFF+/, "").split("\n");
  const lines = rawLines.map(strip);
  const first = lines.find((l) => l.startsWith(";; expect: ") || l.startsWith(";; error: ")) ?? lines[0];
  const pick = (p) => lines.filter((l) => l.startsWith(p)).map((l) => l.slice(p.length));
  const stdin = pick(";; stdin: ");
  const isTest = lines.includes(";; mode: test");
  let outs = ov.out ?? pick(";; out: ");
  let expect = ov.expect ?? (first.startsWith(";; expect: ") ? first.slice(11) : null);
  let error = ov.error ?? (first.startsWith(";; error: ") ? first.slice(10) : null);
  // ネイティブ版の期待が「ファイル:行:列: 説明」なら、位置を errorAt として確かめ、説明だけを比べる
  let autoAt = null;
  if (!ov.error && error !== null) {
    const m = error.match(/^([^:\s]+\.rncl):(\d+):(\d+): (.*)$/s);
    if (m && m[1] === f) { autoAt = [Number(m[2]), Number(m[3])]; error = m[4]; }
  }
  if (ov.out || ov.expect || ov.error) { if (!ov.out) outs = []; if (!ov.expect) expect = null; if (!ov.error) error = null; }
  const wantWarn = ov.warnings ?? pick(";; warning: ");
  const noWarn = lines.includes(";; no-warning");
  const lang = lines.includes(";; lang: ja") ? "ja" : "en";
  const isCode = (w) => /^[EWR]\d{4}$/.test(w);

  let result, warns;
  if (isTest) {
    const r = rana.test(text, { lang });
    warns = r.diagnostics.filter((d) => d.severity === "warning");
    const errs = r.diagnostics.filter((d) => d.severity === "error");
    if (errs.length) result = { err: errs[0].message, code: errs[0].code };
    else {
      const ls = r.results.map((t) => (t.pass ? `ok   ${t.name}` : t.message === "" ? `FAIL ${t.name}` : `FAIL ${t.name}: ${t.message}`));
      const n = r.results.length, k = r.results.filter((t) => t.pass).length;
      ls.push(lang === "ja" ? `;; ${n} 個中 ${k} 個成功` : `;; tests: ${n}, passed: ${k}`);
      result = { ok: ls.join("\n") };
    }
  } else {
    const r = rana.run(text, { stdin: ov.stdin ?? (stdin.length ? stdin.join("\n") + "\n" : ""), args: ov.args ?? [], maxMemoryBytes: ov.maxMemoryBytes ?? 256 * 1024 * 1024, lang });
    warns = r.diagnostics.filter((d) => d.severity === "warning");
    const errs = r.diagnostics.filter((d) => d.severity === "error");
    let io = r.events.map((e) => (e.stream === "err" ? "[stderr] " + e.text : e.text)).join("");
    if (io.endsWith("\n")) io = io.slice(0, -1);
    if (errs.length) result = { err: errs[0].message, code: errs[0].code, from: errs[0].from };
    else if (r.value !== null) result = { ok: r.value };
    else result = { ok: r.exitCode !== 0 ? (io === "" ? "" : io + "\n") + `[exit ${r.exitCode}]` : io };
  }
  const show = (r) => (r.err !== undefined ? "エラー " + r.err : "出力 " + r.ok);
  let ok, msg;
  // 番号なら code と、そうでなければ message に含まれるかを比べる
  const missing = wantWarn.filter((w) => !warns.some((x) => (isCode(w) ? x.code === w : x.message.includes(w))));
  const warnText = warns.map((x) => x.message).join(" / ");
  if (noWarn && warns.length) [ok, msg] = [false, "警告が出ないはずが出ました: " + warnText];
  else if (missing.length) [ok, msg] = [false, `警告 ${missing.join(", ")} が出ていません (出た警告: ${warnText})`];
  else if (outs.length) [ok, msg] = [result.ok === outs.join("\n"), `期待\n${outs.join("\n")}\n実際\n${show(result)}`];
  else if (expect !== null) [ok, msg] = [result.ok === expect, `期待 ${expect} / 実際 ${show(result)}`];
  else if (error !== null)
    [ok, msg] = [result.err !== undefined && (isCode(error) ? result.code === error : result.err.includes(error)), `期待するエラー ${error} / 実際 ${show(result)}`];
  else [ok, msg] = [false, "先頭行に ;; expect: か ;; error: (または ;; out: の行) がありません"];
  // errorAt: [行, 列] (列はコードポイントで数える。ネイティブ版の表示と同じ)。診断の from (UTF-16) と比べる
  const errorAt = ov.errorAt ?? autoAt;
  if (ok && errorAt) {
    const [ln, col] = errorAt;
    const lineStart = text.split("\n").slice(0, ln - 1).reduce((a, l) => a + l.length + 1, 0);
    const want = lineStart + [...text.slice(lineStart)].slice(0, col - 1).join("").length;
    if (result.from !== want) [ok, msg] = [false, `エラーの位置 from ${result.from} / 期待 ${want} (${ln}:${col})`];
  }
  if (ok) { passed++; console.log(`ok   ${f}${ov.out || ov.expect || ov.error ? " (ブラウザ版の期待)" : ""}`); }
  else { failed++; console.log(`FAIL ${f}\n     ${msg}`); }
}
for (const [f, why] of skipped) console.log(`skip ${f}: ${why}`);
console.log(`${passed}/${passed + failed} passed (除いた試験 ${skipped.length} 件)`);
process.exit(failed ? 1 : 0);
