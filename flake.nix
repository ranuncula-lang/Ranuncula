{
  description = "Rana: the standard implementation of the Ranuncula language (Draft 0.13.0)";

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
            version = "0.13.0";
            src = ./.;
            duneVersion = "3";
            buildInputs = [ ocamlPackages.zarith ];
            doCheck = true;
          };
        });
    };
}
