{
  description = "RepoConductor - terminal dashboard for many Git repositories";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    let
      systems = [ "aarch64-darwin" "x86_64-linux" "aarch64-linux" ];

      mkPackages = pkgs:
        let
          repoconductorRaw =
            pkgs.haskellPackages.callCabal2nix "repoconductor" (pkgs.lib.cleanSource ./.) { };

          # The suite needs Git and a pseudo-terminal. Skip it only for the
          # package so the development shell retains the test dependencies.
          repoconductor = pkgs.haskell.lib.compose.justStaticExecutables (
            pkgs.haskell.lib.compose.dontCheck repoconductorRaw
          );
        in {
          inherit repoconductor repoconductorRaw;
        };

      # eachSystem can append the evaluator's host in impure mode.
      bySystem = flake-utils.lib.eachSystemMap systems (system:
        let
          pkgs = import nixpkgs { inherit system; };
          packageSet = mkPackages pkgs;
        in {
          packages.default = packageSet.repoconductor;
          packages.repoconductor = packageSet.repoconductor;

          apps.default = flake-utils.lib.mkApp {
            drv = packageSet.repoconductor;
            name = "repoconductor";
          };

          devShells.default = pkgs.haskellPackages.shellFor {
            packages = _: [ packageSet.repoconductorRaw ];
            buildInputs = with pkgs; [
              cabal-install
              haskell-language-server
              git
            ];
            withHoogle = false;
          };
        });

      outputsFor = name: builtins.mapAttrs (_: outputs: outputs.${name}) bySystem;
    in {
      packages = outputsFor "packages";
      apps = outputsFor "apps";
      devShells = outputsFor "devShells";

      lib.overlayCheck = import ./ci/overlay.nix {
        inherit nixpkgs;
        overlay = self.overlays.default;
      };

      # The keys of final depend on this overlay. Decide them from prev.
      overlays.default = final: prev:
        if builtins.elem prev.stdenv.hostPlatform.system systems then {
          repoconductor = (mkPackages final).repoconductor;
        } else { };
    };
}
