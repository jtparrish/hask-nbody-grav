{
  description = "Haskell Gloss project";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      hPkgs = pkgs.haskellPackages;

      # Automatically reads your .cabal file (including gloss and its C/OpenGL deps)
      project = hPkgs.developPackage {
        root = ./.;
      };
    in
    {
      packages.${system}.default = project;

      devShells.${system}.default = hPkgs.shellFor {
        packages = p: [ project ];
        withHoogle = false;

        nativeBuildInputs = [
          hPkgs.cabal-install
          hPkgs.haskell-language-server
          hPkgs.fourmolu
          hPkgs.hlint
          pkgs.pkg-config
        ];

        # Populates NIX_LDFLAGS and NIX_CFLAGS_COMPILE so `ld` finds -lGL during `cabal build`
        buildInputs = [
          pkgs.libGL
          pkgs.libGLU
          pkgs.freeglut
        ];

        # Ensures OpenGL/GLUT shared libraries are found when running via `cabal run`
        LD_LIBRARY_PATH = pkgs.lib.makeLibraryPath [
          pkgs.libGL
          pkgs.libGLU
          pkgs.freeglut
        ];
      };
    };
}
