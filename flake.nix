{ outputs = { flake-utils, nixpkgs, self }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs {
          inherit system;

          overlays = [ self.overlays.default ];
        };

      in
        { packages.default = pkgs.haskellPackagesCustom.claude;

          devShells.default = pkgs.haskellPackagesCustom.shellFor {
            packages = hpkgs: [
              (pkgs.haskell.lib.doCheck hpkgs.claude)
            ];

            nativeBuildInputs = [
              pkgs.haskell-language-server
              pkgs.stylish-haskell
              pkgs.zlib
              pkgs.pkg-config
            ];

            withHoogle = true;

            doBenchmark = true;
          };
        }
    ) // {
      overlays.default = self: super: {
        haskellPackagesCustom = self.haskellPackages.override (old: {
          overrides =
            let
              hlib = self.haskell.lib.compose;
            in
              self.lib.composeManyExtensions [
                (hlib.packageSourceOverrides {
                  claude = ./.;
                })

                (hlib.packagesFromDirectory {
                  directory = ./dependencies;
                })

                (hself: hsuper: {
                  claude = hlib.dontCheck hsuper.claude;
                })
              ];
        });
      };
    };
}
