{
  description = "Rana: the standard implementation of the Ranuncula language (Ranuncula 0.1 Beta)";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f nixpkgs.legacyPackages.${system});
      # OCaml from nixpkgs (5.x). ocaml-lsp for 4.14 is broken in nixpkgs, so it is not used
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
              # builds the part that runs wasm extensions (wasmhost, wasmtime)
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
            version = "0.11.1";
            src = ./.;
            duneVersion = "3";
            buildInputs = [ ocamlPackages.zarith ];
            # wasmhost (Rust) is built by cargo inside a dune rule. Crates it depends on come from Cargo.lock
            cargoDeps = pkgs.rustPlatform.importCargoLock { lockFile = ./wasmhost/Cargo.lock; };
            cargoRoot = "wasmhost";
            nativeBuildInputs = [ pkgs.cargo pkgs.rustc pkgs.rustPlatform.cargoSetupHook ];
            doCheck = true;
          };
        });
    };
}
