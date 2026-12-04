// Rana のブラウザ版 (wasm_of_ocaml)。ES モジュールとして読み込む。
//
//   import rana from "./rana.js";
//   const r = rana.run(source, { stdin: "", args: [], maxMemoryBytes: 256 * 1024 * 1024 });
//
// default export は run、check、test、tokenize と、version、specVersion を持つ。
// 同じ場所に rana_web.js、code-*.wasm、regex.wasm を置く。Worker の中で使う前提
// (拡張の wasm を同期の WebAssembly.Module で読み込むため)。Node.js 22 以降でも動く。

const loaderUrl = new URL("./rana_web.js", import.meta.url);
const regexUrl = new URL("./regex.wasm", import.meta.url);
const isNode = typeof process !== "undefined" && !!(process.versions && process.versions.node);

async function read(url, asText) {
  if (isNode) {
    const fs = await import("node:fs/promises");
    const b = await fs.readFile(url);
    return asText ? b.toString("utf8") : new Uint8Array(b);
  }
  const r = await fetch(url);
  if (!r.ok) throw new Error(`Rana: ${url} を読めません (${r.status})`);
  return asText ? r.text() : new Uint8Array(await r.arrayBuffer());
}

const ready = new Promise((resolve) => {
  globalThis.__rana_on_ready = resolve;
});
globalThis.__rana_loader_src = loaderUrl.href;

const [code, regex] = await Promise.all([read(loaderUrl, true), read(regexUrl, false)]);

// 読み込み用の JS は CommonJS の形 (Node では require と module.filename で wasm を探す)
let req, mod;
if (isNode) {
  const { createRequire } = await import("node:module");
  const { fileURLToPath } = await import("node:url");
  req = createRequire(loaderUrl);
  mod = { filename: fileURLToPath(loaderUrl) };
}
new Function("require", "module", code)(req, mod);

const api = await ready;
delete globalThis.__rana_on_ready;
api.provide("#stdext/regex", regex);

// 取り決めの外: 試験 (browser/test) が、#extern のモジュールのファイルの代わりにバイト列を与えるために使う
export const __testing = { provide: (path, bytes) => api.provide(path, bytes) };

// 対になっていないサロゲートは U+FFFD にする (Rana の Text は正しい UTF-8 だけを持つ)
const wf = (s) => {
  s = String(s ?? "");
  return typeof s.toWellFormed === "function" ? s.toWellFormed() : s;
};

export default {
  run: (source, options = {}) =>
    api.run(wf(source), {
      stdin: wf(options.stdin),
      args: (options.args ?? []).map(wf),
      maxMemoryBytes: options.maxMemoryBytes,
    }),
  check: (source) => api.check(wf(source)),
  test: (source) => api.test(wf(source)),
  tokenize: (source) => api.tokenize(wf(source)),
  version: api.version,
  specVersion: api.specVersion,
};
