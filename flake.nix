{
  description = "";

  inputs = {
    # This snapshot includes GHC 9.14.2, matching HLS and cabal-install 3.18.2.0.
    nixpkgs.url = "github:NixOS/nixpkgs/haskell-updates";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = {
    self,
    nixpkgs,
    flake-utils,
  }:
    flake-utils.lib.eachDefaultSystem (system: let
      pkgs = nixpkgs.legacyPackages.${system};
      haskellPackages = pkgs.haskell.packages.ghc9142.override {
        overrides = _: super: {
          # Both the server and wai-middleware-static use Scotty 0.30.
          # Allow GHC 9.14's containers 0.8.1 and keep Scotty's tests enabled.
          scotty = pkgs.haskell.lib.overrideCabal super.scotty (old: {
            postPatch = (old.postPatch or "") + ''
              sed -i '/^[[:space:]]*containers[[:space:]]/s/< 0\.8,/< 0.9,/' scotty.cabal
              # Warp now rejects the socket test's malformed HTTP/1.1 requests.
              substituteInPlace test/Web/ScottySpec.hs \
                --replace-fail 'HTTP/1.1\r\n\n' 'HTTP/1.1\r\nHost: localhost\r\n\r\n'
            '';
          });
          # relude's doctest suite fails under GHC 9.14; minio-hs needs it, so skip its tests.
          relude = pkgs.haskell.lib.dontCheck super.relude;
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
        # The server's Hackage dependencies, so cabal finds them already built.
        extraDependencies = p: { libraryHaskellDepends = with p; [
          async
          blaze-html
          conduit
          crypton
          http-client
          http-types
          mr-env
          scotty
          string-conversions
          wai-extra
          wai-middleware-static
          warp
        ] ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [
          # minio-hs is left out on Darwin: its dependency crypton-x509-system
          # does not build from nixpkgs there, so cabal builds it and its TLS
          # dependencies into the Cabal store instead.
          minio-hs
        ]; };
        buildInputs = with pkgs; [
          haskellPackages.blaze-from-html
          cabal-install
          haskellPackages.haskell-language-server
          haskellPackages.zlib
          nodejs_22
          pkg-config
          zlib
        ];
      };
    });
}
