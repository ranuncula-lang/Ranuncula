// ブラウザ版で意味を持たない試験の扱い (tests/cases の名前 -> 扱い)
//   skip: 除く (理由)
//   out / expect / error: ブラウザ版で期待する結果 (取り決めの値: ファイルなどは err (io-error ...)、
//         io.exists? は false、io.env は none。WASI などの import を持つ拡張は読み込みの段階でエラー)
//   errorAt: [行, 列] 診断の位置 (from) も確かめる
//   warnings: 期待する警告
//   args: io.args に渡す引数、stdin: 標準入力
//   source: ソースを書き換える関数、maxMemoryBytes: メモリの上限 (既定 256MB)

const importErr = "the browser version cannot use modules with imports such as WASI";
const wasi = { error: importErr + " (import: wasi_snapshot_preview1." };
// U+FFFD (Node が正しくないバイトを読み替えたもの) を、対になっていないサロゲート U+D800 にする
const lone = (t) => t.replaceAll("\uFFFD", "\uD800");
const na = (p) => `err (io-error "${p}: not available in the browser version")`;

export const overrides = {
  // 位置はメッセージではなく診断の from と to で返す
  "err_sugar_pos.rncl": { error: "E0403", errorAt: [4, 20] },
  // ブラウザ版のソースは main.rncl なので、#project は無視されずに読まれる
  "v13_project_single_file.rncl": { expect: "7", warnings: ["W0010"] },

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
  "v26_d2_run_signal.rncl": { out: ["err", "err"] },
  "v26_d1_write_file_errors.rncl": { out: [na("_no_such_v26/x.txt"), "true"] },
  "v15_io_env.rncl": { out: ["false", "none"] },
  "v15_io_exists.rncl": { out: ["#list(false false false)"] },
  "v16_io_exists.rncl": { out: ["#list(false false)"] },
  "v15_io_list_dir.rncl": { out: [na("cases/wasm_modules"), na("no_such_dir_15")] },
  "v15_io_list_dir_file.rncl": { out: [na("cases/v15_io_list_dir_file.rncl")] },
  "v17_n40_list_dir_invalid_utf8.rncl": { out: ["true"] },
  "v17_n40_env_invalid_utf8.rncl": { out: ["none"] },
  "v13_project_missing/main.rncl": { skip: "#project の sources のファイルを読む試験。ブラウザ版はファイルを読まない" },
  "v21_d51_file_dir.rncl": { out: ["#list(false false false false false false)"] },
  "v21_d51_real_path.rncl": { out: ['#list("false" "false" "err (io-error \\"_no_such_v21/x: not available in the browser version\\")")'] },
  // 0.22: io.glob はブラウザ版では err (io-error ...)、io.current-dir は "/"、ファイルの情報はすべて false
  "v22_d51_glob.rncl": { out: ["cases/glob_fixture/*.txt", "cases/glob_fixture/**/*.txt", "cases/glob_fixture/sub/*", "cases/glob_fixture/b.rncl", "cases/glob_fixture/none.txt", "cases/no_such_v22/*"].map(na) },
  "v23_n63_glob_dot.rncl": { out: ["cases/glob_fixture/*.txt", "cases/glob_fixture/.*.txt", "cases/glob_fixture/.hidden.txt", "cases/glob_fixture/.hdir/**/*.txt", "cases/glob_fixture/**/x.txt"].map(na) },
  "v23_n64_glob_trailing.rncl": { out: ["cases/glob_fixture/sub/**", "**/glob_fixture/**/*.txt"].map(na) },
  "v23_n65_glob_symlink.rncl": { out: ["cases/glob_fixture/**/*.txt", "cases/glob_fixture/loop/a.*"].map(na) },
  "v24_n71_glob_dot_prefix.rncl": { out: ["./cases/glob_fixture/*.txt", "./cases/./glob_fixture/a.txt"].map(na) },
  "v26_a3_dir_needs_ns/main.rncl": { skip: "フォルダを指定して複数のソースを読む試験。ブラウザ版は1つのソースだけを受け取る" },
  "v26_c9_read_line_crlf.rncl": { stdin: "a\r\nb\nc" },
  "v27_n80_read_line_lone_cr.rncl": { stdin: "a\nb\r" },
  "v23_n66_glob_no_star.rncl": { out: ["cases/glob_fixture/a.txt", "cases/glob_fixture/none.txt", "cases/no_such_v23/x.txt"].map(na) },
  "v22_d51_current_dir.rncl": { out: ['#list(true false)'] },
  "v22_n57_device.rncl": { out: ["#list(false false false)"] },
  "v22_n60_real_path_invalid_utf8.rncl": { out: [na("bad_utf8_link")] },
  "v20_d43_make_remove.rncl": { out: [na("_v20_dir.tmp"), na("_v20_dir.tmp"), na("_v20_no_such/x"), na("_v20_file.tmp"), na("_v20_file.tmp"), na("_v20_file.tmp"), na("_v20_file.tmp"), na("_v20_dir.tmp")] },

  // JS の文字列は UTF-8 として正しくない引数を持てない。対になっていないサロゲートが U+FFFD になることを確かめる
  "v17_n41_args_replacement.rncl": { args: ["a\uD800b", "x\uDC00", "ok"], out: ['#list("a�b" "x�" "ok")'] },

  // UTF-8 として正しくないソース (N43): Node で読むと U+FFFD になるので、そこを対になっていないサロゲートに戻す。
  // ブラウザ版はソースを UTF-16 で受け取るので、対になっていないサロゲートを同じくエラーにする
  "v18_n43_invalid_in_string.rncl": { source: lone, error: "syntax error [E0607]: the source contains an unpaired surrogate (U+D800)", errorAt: [4, 12] },
  "v18_n43_invalid_in_comment.rncl": { source: lone, error: "syntax error [E0607]: the source contains an unpaired surrogate (U+D800)", errorAt: [4, 15] },
  "v18_n43_invalid_surrogate.rncl": { source: lone, error: "syntax error [E0607]: the source contains an unpaired surrogate (U+D800)", errorAt: [3, 9] },
  "v18_n43_first_invalid.rncl": { source: lone, error: "syntax error [E0607]: the source contains an unpaired surrogate (U+D800)", errorAt: [4, 3] },
  // 標準入力 (N44): JS の文字列で受け取るので、対になっていないサロゲート1つを U+FFFD 1つにする
  "v18_n44_stdin_invalid.rncl": {
    stdin: "a\uD800b\nx\uDC00(y\n\uDC00\uD800z\n",
    out: ['some "a\uFFFDb"', 'some "x\uFFFD(y"', '"\uFFFD\uFFFDz\\n"'],
  },
  // D64: io.read-all-bytes は、JS の文字列で受け取った標準入力を UTF-8 にしたバイト列 (対になっていないサロゲートは U+FFFD の EF BF BD)
  "v23_d64_read_all_bytes.rncl": { stdin: "a\uD800b\nx\n", out: ["#bytes(97 239 191 189 98 10 120 10)"] },
  // D64: io.read-bytes と io.write-bytes は、ブラウザ版では io.read-file と同じく err (io-error ...)
  "v23_d64_bytes_io.rncl": { out: ["_v23_bytes.tmp", "_v23_bytes.tmp", "_v23_bytes.tmp", "_no_such_dir/x.bin", "_no_such_dir/x.bin", "_v23_bytes.tmp"].map(na) },

  // 20 万要素のリストを評価のスタックに積む試験。使っているメモリはネイティブ版で約 130MB、ブラウザ版 (wasm の GC オブジェクト) で
  // 120〜200MB あり、既定の上限 256MB に回収前のゴミが加わると「メモリが足りません」になることがある。上限を 1GB にして確かめる
  "v14_extern_long_list.rncl": { maxMemoryBytes: 1024 * 1024 * 1024 },
};
