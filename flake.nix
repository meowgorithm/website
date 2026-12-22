{
  description = "";

  inputs = {
    # nixpkgs-unstable, locked to a specific revision in flake.lock.
    # Pinned to unstable (not a stable release branch) because stable
    # nixos-25.05 only ships GHC 9.10.1/9.10.2, while the Dockerfile
    # builds with GHC 9.10.3.
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = {
    self,
    nixpkgs,
    flake-utils,
  }:
    flake-utils.lib.eachDefaultSystem (system: let
      ghcVersion = "ghc9103";

      pkgs = nixpkgs.legacyPackages.${system};

      haskellPackages = pkgs.haskell.packages.${ghcVersion}.override {
        overrides = _: super: {
          # The locked package set already has 0.30. Avoid running cabal2nix for it.
          scotty = pkgs.haskell.lib.dontCheck super.scotty_0_30;
        };
      };

      # Use the same source trees in a full checkout and the two Fly build stages.
      source = paths: pkgs.lib.fileset.toSource {
        root = ./.;
        fileset = pkgs.lib.fileset.unions paths;
      };

      static = pkgs.buildNpmPackage {
        name = "static";
        src = source [./package.json ./package-lock.json ./vite.config.ts ./js ./css];
        npmDepsHash = "sha256-6U5OSv1NCHAkVvCI0ZwsD9ql/5yhOji9djs9AGmIr7A="; # regenerate with: replace with pkgs.lib.fakeHash and read the hash from the build error
        installPhase = ''
          mkdir $out
          cp -r static/ $out
        '';
      };

      webserver = haskellPackages.callCabal2nix "rocha"
        (source [./rocha.cabal ./LICENSE ./CHANGELOG.md ./app]) {};
    in {
      packages = {
        inherit static webserver;

        # The executable alone doesn't retain the libraries used to compile it.
        cache = pkgs.linkFarmFromDrvs "website-cache" ([
          webserver
          static
          static.npmDeps
        ] ++ pkgs.haskell.lib.getHaskellBuildInputs webserver);

        default = let
          name = "website";
        in
          pkgs.stdenv.mkDerivation {
            name = name;
            phases = ["installPhase"];
            buildInputs = [webserver static];
            installPhase = ''
              mkdir -p $out/bin
              cp -r ${webserver}/bin/webserver $out
              cp -r ${static}/static $out
              ln -s ${webserver}/bin/webserver $out/bin/${name} # for 'nix run'
            '';
          };
      };

      devShells.default = haskellPackages.shellFor {
        packages = p: [];
        buildInputs = with pkgs; [
          haskellPackages.blaze-from-html
          haskellPackages.cabal-install
          haskellPackages.haskell-language-server
          haskellPackages.zlib
          nodejs_22
          zlib
        ];
      };
    });
}
