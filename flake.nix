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

      # Elm package sources from GitHub and a snapshot of the package registry
      # from Tigris, laid out like Elm's package cache (~/.elm/0.19.3/packages).
      elmPackage = name: version: hash:
        pkgs.fetchzip {
          url = "https://github.com/elm/${name}/archive/${version}.tar.gz";
          inherit hash;
        };
      elmPackages = pkgs.linkFarm "elm-packages" [
        { name = "0.19.3/packages/registry.dat"; path = pkgs.fetchurl { url = "https://rocha-website-public.t3.tigrisbucket.io/elm/0.19.3/registry.dat"; hash = "sha256-MTkb1VF+lGLXRpNh3m/YHePyxpda80OPTOiNNKgWfbE="; }; }
        { name = "0.19.3/packages/elm/browser/1.0.2"; path = elmPackage "browser" "1.0.2" "sha256-wEn+dtuv+Vp0Olc8nr+dnCPRS6wxVDqAHvUuCAW3wyA="; }
        { name = "0.19.3/packages/elm/core/1.0.5"; path = elmPackage "core" "1.0.5" "sha256-dNcLuuyiHQFI5qKoYaxYxDX+t5Oj25J0IbjM5FBcfTw="; }
        { name = "0.19.3/packages/elm/html/1.0.0"; path = elmPackage "html" "1.0.0" "sha256-iqxHGFI4gJgQa3+6DxdNwPdc7TdgXxsv3fsUJdMxYZY="; }
        { name = "0.19.3/packages/elm/json/1.1.3"; path = elmPackage "json" "1.1.3" "sha256-n0UqN8c5XPBw2Sd+pMPjXCGL6Nd5GZjnXWIHjr1BqcM="; }
        { name = "0.19.3/packages/elm/url/1.0.0"; path = elmPackage "url" "1.0.0" "sha256-+iGXYvO1LBuTAHg2pCtcJOR5aQoOgxKFtDLWfyKRUbg="; }
        { name = "0.19.3/packages/elm/time/1.0.0"; path = elmPackage "time" "1.0.0" "sha256-NOTelLQwkzko/WsNoq1rvoEMHZd+NC8k+Mj9QOEWCnM="; }
        { name = "0.19.3/packages/elm/virtual-dom/1.0.3"; path = elmPackage "virtual-dom" "1.0.3" "sha256-yfQ16zr7ji63nurnvUpn1iAcM69R/R7JfRsDejT3Xq4="; }
        { name = "0.19.3/packages/elm/svg/1.0.1"; path = elmPackage "svg" "1.0.1" "sha256-dGOQuIfUn3NEzHDe0WveUIdumKvjDx8uNUUmEe5gGsc="; }
      ];

      static = pkgs.buildNpmPackage {
        name = "static";
        src = source [./package.json ./package-lock.json ./vite.config.js ./elm.json ./assets ./frontend ./public];
        npmDepsHash = "sha256-v+4GshG+An8ZUEEnt+0RtpqTovwFdY6AqWGzxQfYYmg="; # regenerate with: replace with pkgs.lib.fakeHash and read the hash from the build error
        # The npm `elm` package finds its packages in ELM_HOME, so the build needs
        # no network. Elm writes lock and docs files there, so it must be a
        # writable copy rather than the store paths, and the npm build hook runs
        # preBuild before `npm run build`, so the build sees it.
        preBuild = ''
          cp -rL ${elmPackages} elm-home
          chmod -R u+w elm-home
          export ELM_HOME="$PWD/elm-home"
        '';
        installPhase = ''
          mkdir $out
          cp -r static/ $out
        '';
      };

      webserver = haskellPackages.callCabal2nix "rocha"
        (source [./rocha.cabal ./LICENSE ./CHANGELOG.md ./server ./keys/christian-rocha.asc ./assets/img/og-background.png]) {};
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

      # nix fmt formats the Haskell and Elm sources; nix fmt -- --check only checks them.
      formatter = pkgs.writeShellApplication {
        name = "fmt";
        runtimeInputs = [haskellPackages.fourmolu pkgs.elmPackages.elm-format];
        text = ''
          if [ "''${1:-}" = --check ]; then
            fourmolu --mode check server test
            elm-format --validate frontend
          else
            fourmolu --mode inplace server test
            elm-format --yes frontend
          fi
        '';
      };

      devShells.default = haskellPackages.shellFor {
        packages = p: [];
        # The server's Hackage dependencies, so cabal finds them already built.
        extraDependencies = p: { libraryHaskellDepends = with p; [
          aeson
          async
          blaze-html
          conduit
          crypton
          http-client
          http-types
          iproute
          JuicyPixels
          mr-env
          network-uri
          ram
          random
          Rasterific
          scotty
          string-conversions
          tz
          uuid-types
          wai-extra
          wai-middleware-static
          warp
        ] ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [
          # minio-hs and http-client-tls are left out on Darwin: their
          # dependency crypton-x509-system does not build from nixpkgs there,
          # so cabal builds them and their TLS dependencies into the Cabal
          # store instead.
          http-client-tls
          minio-hs
        ]; };
        buildInputs = with pkgs; [
          haskellPackages.blaze-from-html
          cabal-install
          haskellPackages.haskell-language-server
          haskellPackages.zlib
          haskellPackages.fourmolu
          pkgs.elmPackages.elm-format
          nodejs_22
          pkg-config
          zlib
        ];
      };
    });
}
