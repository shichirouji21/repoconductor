# Check the actual nixpkgs fixed point without forcing any package builds.
{ nixpkgs, overlay }:
let
  supported = [ "aarch64-darwin" "x86_64-linux" "aarch64-linux" ];
  unsupported = [ "x86_64-darwin" "i686-linux" "riscv64-linux" ];

  check = system:
    let
      packages = overlays: import nixpkgs {
        inherit system overlays;
        config = { };
      };
      before = packages [ ];
      after = packages [ overlay ];
      expected = builtins.elem system supported;
      # Deciding which names to add must not force final, even indirectly.
      names = builtins.attrNames (overlay (throw "forced final to decide keys") before);
    in
      assert before.stdenv.hostPlatform.system == system;
      assert after.stdenv.hostPlatform.system == system;
      assert !(before ? repoconductor);
      assert (after ? repoconductor) == expected;
      assert names == (if expected then [ "repoconductor" ] else [ ]);
      { inherit system names; };
in
  map check (supported ++ unsupported)
