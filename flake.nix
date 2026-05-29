{
  description = "RepoConductor - terminal dashboard for many Git repositories";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    let
      mkPackages = pkgs:
        let
          haskellPackages = pkgs.haskellPackages;

          repoconductorRaw =
            haskellPackages.callCabal2nix "repoconductor" (pkgs.lib.cleanSource ./.) { };

          repoconductor = pkgs.haskell.lib.compose.justStaticExecutables (
            repoconductorRaw.overrideAttrs (old: {
              postInstall = (old.postInstall or "") + ''
                install -Dm644 ${./completions/repoconductor.bash} \
                  $out/share/bash-completion/completions/repoconductor
                install -Dm644 ${./completions/_repoconductor} \
                  $out/share/zsh/site-functions/_repoconductor
                install -Dm644 ${./completions/repoconductor.fish} \
                  $out/share/fish/vendor_completions.d/repoconductor.fish
              '';
            })
          );
        in {
          inherit repoconductor repoconductorRaw;
        };
    in
    flake-utils.lib.eachDefaultSystem (system:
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
      }) // {
        overlays.default = final: _prev: {
          repoconductor = (mkPackages final).repoconductor;
        };
      };
}
