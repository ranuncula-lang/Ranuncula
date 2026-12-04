{
  description = "Rana: the standard implementation of the Ranuncula language (Draft 0.15.0)";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
      # nixpkgs 標準の OCaml (5.x)。4.14 用の ocaml-lsp は nixpkgs で broken のため使わない
      ocamlPackagesOf = pkgs: pkgs.ocamlPackages;
    in
    {
      devShells = forAllSystems (pkgs:
        let ocamlPackages = ocamlPackagesOf pkgs; in
        {
          default = pkgs.mkShell {
            packages = [
              ocamlPackages.ocaml
              ocamlPackages.dune_3
              ocamlPackages.findlib
              ocamlPackages.zarith
              # wasm の拡張を動かす部分 (wasmhost、wasmtime) を作る
              pkgs.cargo
              pkgs.rustc
              ocamlPackages.ocaml-lsp
              ocamlPackages.ocamlformat
              ocamlPackages.utop
            ];
          };
        });

      packages = forAllSystems (pkgs:
        let ocamlPackages = ocamlPackagesOf pkgs; in
        {
          default = ocamlPackages.buildDunePackage {
            pname = "rana";
            version = "0.15.0";
            src = ./.;
            duneVersion = "3";
            buildInputs = [ ocamlPackages.zarith ];
            # wasmhost (Rust) は dune の規則の中で cargo が作る。依存する crate は Cargo.lock から用意する
            cargoDeps = pkgs.rustPlatform.importCargoLock { lockFile = ./wasmhost/Cargo.lock; };
            cargoRoot = "wasmhost";
            nativeBuildInputs = [ pkgs.cargo pkgs.rustc pkgs.rustPlatform.cargoSetupHook ];
            doCheck = true;
          };
        });
    };
}
