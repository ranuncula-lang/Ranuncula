// ブラウザ版で意味を持たない試験の扱い (tests/cases の名前 -> 扱い)
//   skip: 除く (理由)
//   out / expect / error: ブラウザ版で期待する結果 (取り決めの値: ファイルなどは err (io-error ...)、
//         io.exists? は false、io.env は none。WASI などの import を持つ拡張は読み込みの段階でエラー)
//   errorAt: [行, 列] 診断の位置 (from) も確かめる
//   warnings: 期待する警告
//   args: io.args に渡す引数

const importErr = "ブラウザ版では import を持つモジュール (WASI など) は使えません";
const wasi = { error: importErr + " (import: wasi_snapshot_preview1." };
const na = (p) => `err (io-error "${p}: ブラウザ版では使えません")`;

export const overrides = {
  // 位置はメッセージではなく診断の from と to で返す
  "err_sugar_pos.rncl": { error: "型エラー: 引数の型が合いません", errorAt: [4, 20] },
  // ブラウザ版のソースは main.rncl なので、#project は無視されずに読まれる
  "v13_project_single_file.rncl": { expect: "7", warnings: ['`#project` の spec "0.13"'] },

  // WASI などの import を持つ拡張
  "n32_extern_shared_instance.rncl": wasi,
  "n35_extern_io_constant.rncl": wasi,
  "n36_proc_exit.rncl": wasi,
  "v14_extern_import_needs_io.rncl": wasi,
  "v14_extern_io_not_run.rncl": wasi,
  "v14_extern_io_state.rncl": wasi,
  "v14_extern_unknown_import.rncl": { error: importErr + " (import: env.host_thing)" },
  "v15_extern_io_constant_args.rncl": wasi,
  "v15_extern_io_constant_not_run.rncl": wasi,
  "v15_proc_exit_range.rncl": wasi,
  "v17_n41_wasi_argv.rncl": wasi,
  "v17_n41_wasi_env.rncl": wasi,

  // ファイル、フォルダ、別のプログラム、環境変数
  "v13_io_files.rncl": { out: [na("_v13_io_files.tmp"), na("_v13_io_files.tmp"), na("_no_such_dir/x.txt")] },
  "v13_io_run.rncl": { out: [na("sh"), "[exit 1]"] },
  "v15_io_env.rncl": { out: ["false", "none"] },
  "v15_io_exists.rncl": { out: ["#list(false false false)"] },
  "v16_io_exists.rncl": { out: ["#list(false false)"] },
  "v15_io_list_dir.rncl": { out: [na("cases/wasm_modules"), na("no_such_dir_15")] },
  "v15_io_list_dir_file.rncl": { out: [na("cases/v15_io_list_dir_file.rncl")] },
  "v17_n40_list_dir_invalid_utf8.rncl": { out: ["true"] },
  "v17_n40_env_invalid_utf8.rncl": { out: ["none"] },

  // JS の文字列は UTF-8 として正しくない引数を持てない。対になっていないサロゲートが U+FFFD になることを確かめる
  "v17_n41_args_replacement.rncl": { args: ["a\uD800b", "x\uDC00", "ok"], out: ['#list("a�b" "x�" "ok")'] },
};
