(** 入出力のうち、処理系の環境に依存するもの (仕様「Io と入出力」)。
    標準入出力は Prims の out_fn などで差し替えるので、ここには含めない。 *)

type error =
  | Not_found  (** file-not-found *)
  | Denied  (** permission-denied *)
  | Other of string  (** io-error (説明) *)

(** 1970-01-01 からのミリ秒 (io.now) *)
val now_ms : unit -> float

(** 単調な時計 (ナノ秒。io.monotonic) *)
val monotonic_ns : unit -> int64

(** OS の乱数のバイト列 (io.seed)。得られなければ None *)
val random_bytes : int -> string option

(** 環境変数 (io.env) と、その一覧 ("名前=値") *)
val getenv : string -> string option
val environment : unit -> string list

(** ファイルとフォルダ。list_dir の名前は並べ替えない *)
val read_file : string -> (string, error) result
val write_file : string -> string -> (unit, error) result
val list_dir : string -> (string list, error) result
val exists : string -> bool

(** パスが通常のファイルか、フォルダか (D51、N57)。シンボリックリンクはたどる。パスに何もなければ false。
    デバイスや名前付きパイプなどは、どちらも false *)
val is_file : string -> bool
val is_dir : string -> bool

(** シンボリックリンクか (たどらない。io.glob の ** がリンクのフォルダに入らないため) *)
val is_link : string -> bool

(** 処理系を起動したフォルダの絶対パス (io.current-dir)。ブラウザ版は "/" *)
val current_dir : unit -> string

(* io.glob が使えるか (ブラウザ版はファイルシステムがないので false。io.glob は err (io-error ...) を返す) *)
val glob_supported : bool

(** シンボリックリンクをたどり、. と .. を除いた絶対パス (io.real-path) *)
val real_path : string -> (string, error) result

(** ファイルを1つ消す (フォルダは消さない)。フォルダを1つ作る (途中のフォルダは作らない。同じ名前のフォルダがあれば成功) *)
val remove_file : string -> (unit, error) result
val make_dir : string -> (unit, error) result

(** 別のプログラムを起動し、終わるのを待つ (io.run)。終了コード、標準出力、標準エラー出力 *)
val run_program : string -> string list -> string -> (int * string * string, error) result

(** #extern のモジュールのファイルを読む (バイト列) *)
val read_module : string -> (string, string) result

(** 標準の拡張 regex のモジュールのバイト列 *)
val stdext_regex : unit -> string

(** 使っているメモリの量 (KB)。測れない場合は None *)
val heap_kb : unit -> int option

(** ファイルの代わりに、名前に対応するバイト列を与える。ブラウザ版で、#extern のモジュール
    (read_module) と標準の拡張 regex ("#stdext/regex") に使う。ネイティブ版では何もしない *)
val provide : string -> string -> unit

(** 使っているメモリが上限を何回続けて超えたら「メモリが足りません」にするか。
    ネイティブ版は 1。ブラウザ版の heap_kb はまだ回収されていないゴミを含むので、
    回収されるのを待つために、続けて超えた場合だけ失敗にする *)
val over_limit_checks : int
