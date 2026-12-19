{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-25.11";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs { inherit system; };
        hsPkgs = pkgs.haskell.packages.ghc96;
        stack = pkgs.symlinkJoin {
          name = "stack";
          paths = [ pkgs.stack ];
          nativeBuildInputs = [ pkgs.makeWrapper ];
          postBuild = ''
            wrapProgram $out/bin/stack \
              --add-flags "--no-nix --system-ghc --no-install-ghc"
          '';
        };
      in {
        devShells.default = pkgs.mkShell {
          nativeBuildInputs = [
            pkgs.pkg-config
          ];
          buildInputs = [
            # Haskell Tools
            hsPkgs.ghc
            pkgs.cabal-install
            stack
            hsPkgs.fourmolu
            hsPkgs.hlint
            hsPkgs.haskell-language-server
            # C libraries needed by Haskell deps and GHC runtime
            pkgs.zlib
            pkgs.zstd
            pkgs.xz
            pkgs.bzip2
            pkgs.libffi
            pkgs.gmp
            pkgs.ncurses
            # Other tools
            pkgs.bash # Workaround for copilot breaking in nix+direnv shells
            pkgs.git
            pkgs.gh
            pkgs.jujutsu
          ];
        };
      });
}
