// Rana のブラウザ版 (wasm_of_ocaml)。ES モジュールとして読み込む。
//
//   import rana from "./rana.js";
//   const r = rana.run(source, { stdin: "", args: [], maxMemoryBytes: 256 * 1024 * 1024, lang: "en" });
//
// default export は run、check、test、tokenize と、version、specVersion を持つ。
// run、check、test の options の lang ("en" か "ja"。省略時は "en") は、診断の文面の言語 (0.27、D65)。
// 診断は { severity, message, from, to, code } (code は E0402 などの番号)。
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

// args と stdin の対になっていないサロゲートは、1つを U+FFFD 1つにする (仕様「Io と入出力」、N44)。
// ソースの対になっていないサロゲートは置き換えず、Rana がエラーにする (仕様「ソースの文字コード」、N43)。
// tokenize (強調表示) だけは、止まらないように置き換えてから切り分ける (位置は変わらない)
const wf = (s) => {
  s = String(s ?? "");
  return typeof s.toWellFormed === "function" ? s.toWellFormed() : s;
};

// 式の入れ子が深すぎると、構文解析・展開・型検査が wasm のスタックを使い切り、RangeError になる
// (wasm の中では捕まえられない)。ネイティブ版と同じ診断にして返す
const lang = (options) => ({ lang: options?.lang === "ja" ? "ja" : "en" });
const limit = (options) => [api.nestingLimit(lang(options))];
const guard = (f, onLimit) => {
  try {
    return f();
  } catch (e) {
    if (e instanceof RangeError) return onLimit();
    throw e;
  }
};

export default {
  run: (source, options = {}) =>
    guard(
      () =>
        api.run(String(source ?? ""), {
          stdin: wf(options.stdin),
          args: (options.args ?? []).map(wf),
          maxMemoryBytes: options.maxMemoryBytes,
          ...lang(options),
        }),
      // 検査の段階のエラーなので、終了コードは 2 (D49)
      () => ({ events: [], exitCode: 2, value: null, diagnostics: limit(options) }),
    ),
  check: (source, options = {}) => guard(() => api.check(String(source ?? ""), lang(options)), () => ({ diagnostics: limit(options) })),
  test: (source, options = {}) =>
    guard(() => api.test(String(source ?? ""), lang(options)), () => ({ results: [], exitCode: 2, diagnostics: limit(options) })),
  tokenize: (source) => api.tokenize(wf(source)),
  version: api.version,
  specVersion: api.specVersion,
};
