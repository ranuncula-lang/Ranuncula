(** wasm の拡張のモジュールを読み込んで関数を呼ぶ (仕様「拡張」)。
    ネイティブ版は wasmtime、ブラウザ版は JS の WebAssembly API で動かす。 *)

type t

(** モジュールのバイト列を読み込む。ブラウザ版では、import を持つモジュールはここでエラーにする *)
val load : string -> (t, string) result

(** import の一覧 (モジュール名、名前) *)
val imports : t -> (string * string) list

(** 公開している関数の名前 *)
val exports : t -> string list

type outcome = Done of string | Trap of string | Exit of int

(** 関数を呼ぶ。引数と結果は仕様「受け渡しの形」のバイト列。io は Io で宣言した関数の呼び出し (0.26、C-2):
    Io で宣言した関数はモジュールごとに1つのインスタンスを使い続け、Io なしの関数は呼ぶたびに新しいインスタンスを使う *)
val call : t -> io:bool -> string -> string -> outcome

type abi = Abi of int | Abi_missing | Abi_trap of string

(** 受け渡しの形の版 (ranuncula_abi_version : () -> i32 の結果、D55)。
    Abi_missing は、この関数を公開していないか、型が () -> i32 でない場合。版を読むためだけのインスタンスで呼ぶ *)
val abi_version : t -> abi

(** WASI に渡す引数 (argv[0] を含む) と環境変数 ("名前=値")。最初の call の前に呼ぶ *)
val set_wasi : t -> args:string list -> env:string list -> unit
