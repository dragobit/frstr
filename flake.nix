{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    opam-repository.url = "github:ocaml/opam-repository";
    opam-repository.flake = false;
    opam-nix.url = "github:tweag/opam-nix";
  };
  outputs =
    {
      self,
      flake-utils,
      opam-nix,
      nixpkgs,
      opam-repository,
    }@inputs:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        on = opam-nix.lib.${system};
        query = {
          ocaml-base-compiler = "5.2.0";
          ocaml-lsp-server = "*";
        };
        localPackagesQuery = builtins.mapAttrs (_: pkgs.lib.last) (on.listRepo (on.makeOpamRepo ./.));
        scope = on.buildOpamProject' { repos = [ "${opam-repository}" ]; } ./. query;
        overlay = final: prev: {
          forester = prev.forester.overrideAttrs (_: {
            doNixSupport = false;
          });
          forester-ui-experiments = prev.forester-ui-experiments.overrideAttrs (_: {
            doNixSupport = false;
          });
        };
        scope' = scope.overrideScope' overlay;
        main = scope'.forester;
        devPackages = builtins.attrValues (pkgs.lib.getAttrs (builtins.attrNames query) scope');
        forester-packages = pkgs.lib.getAttrs (builtins.attrNames localPackagesQuery) scope';
      in
      {
        legacyPackages = scope';
        packages.default = forester-packages.forester;
        devShells.default = pkgs.mkShell {
          inputsFrom = [
            forester-packages.forester
            forester-packages.forester-ui-experiments
            # main
            # scope'.forester-ui-experiments
          ];
          buildInputs = devPackages;
        };
      }
    );
}
