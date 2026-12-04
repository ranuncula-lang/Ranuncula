// 付録のサンプル (examples/sample) をブラウザ版で動かし、245 を出すことを確かめる。
// ブラウザ版は1つのソースだけを受け取るので、lib.rncl と main.rncl をつないで渡す
// (どちらも #ns だけからなるので、つないでも意味は変わらない)。
import { readFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { pathToFileURL } from "node:url";
const [dist, dir] = process.argv.slice(2).map((p) => resolve(p));
const { default: rana } = await import(pathToFileURL(join(dist, "rana.js")).href);
const src = ["lib.rncl", "main.rncl"].map((f) => readFileSync(join(dir, f), "utf8")).join(" ,\n");
const r = rana.run(src);
console.log(`付録のサンプル: ${r.value} (exitCode ${r.exitCode}${r.diagnostics.length ? ", " + JSON.stringify(r.diagnostics) : ""})`);
process.exit(r.value === "245" ? 0 : 1);
