// The browser build of Rana (wasm_of_ocaml). Load it as an ES module.
//
//   import rana from "./rana.js";
//   const r = rana.run(source, { stdin: "", args: [], maxMemoryBytes: 256 * 1024 * 1024 });
//
// The default export has run, check, test, tokenize, version and languageVersion.
// Diagnostics are { severity, message, from, to, code } (code is a code such as E0402).
// Put rana_web.js, code-*.wasm and regex.wasm in the same place. Meant to be used inside a Worker
// (extension wasm is loaded with the synchronous WebAssembly.Module). Also works on Node.js 22 or later.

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
  if (!r.ok) throw new Error(`Rana: cannot read ${url} (${r.status})`);
  return asText ? r.text() : new Uint8Array(await r.arrayBuffer());
}

const ready = new Promise((resolve) => {
  globalThis.__rana_on_ready = resolve;
});
globalThis.__rana_loader_src = loaderUrl.href;

const [code, regex] = await Promise.all([read(loaderUrl, true), read(regexUrl, false)]);

// the loader JS is CommonJS (on Node it finds the wasm with require and module.filename)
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

// outside the contract: used by the tests (browser/test) to supply bytes instead of #extern module files
export const __testing = { provide: (path, bytes) => api.provide(path, bytes) };

// unpaired surrogates in args and stdin are each replaced with one U+FFFD (reference "Io and input/output", N44).
// unpaired surrogates in the source are not replaced; Rana reports an error (reference "Source encoding", N43).
// only tokenize (highlighting) replaces them first so it does not stop (positions do not change)
const wf = (s) => {
  s = String(s ?? "");
  return typeof s.toWellFormed === "function" ? s.toWellFormed() : s;
};

// if expressions are nested too deeply, parsing, expansion and type checking exhaust the wasm stack and raise RangeError
// (which cannot be caught inside wasm). Return the same diagnostic as the native build
const limit = () => [api.nestingLimit()];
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
        }),
      // an error of the check stage, so the exit code is 2 (D49)
      () => ({ events: [], exitCode: 2, value: null, diagnostics: limit() }),
    ),
  check: (source) => guard(() => api.check(String(source ?? "")), () => ({ diagnostics: limit() })),
  test: (source) =>
    guard(() => api.test(String(source ?? "")), () => ({ results: [], exitCode: 2, diagnostics: limit() })),
  tokenize: (source) => api.tokenize(wf(source)),
  version: api.version,
  languageVersion: api.languageVersion,
};
