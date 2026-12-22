# AGENTS.md

Personal website ("rocha"): a Haskell webserver that serves HTML pages generated server-side, plus a small TypeScript/SCSS frontend compiled by Vite.

## Two toolchains

This repo intentionally mixes two build systems. Both must work for a full build:

1. **Haskell server** (`app/`, built with cabal, executable `webserver`)
2. **Frontend assets** (`js/`, `css/` → compiled by Vite into `static/`)

## Commands

### Frontend
```sh
npm install        # first time
npm run build      # vite build (outputs static/main.js and static/main.css)
npm start          # vite build --watch (dev mode, same output dir)
```

### Server
```sh
nix develop        # GHC 9.14.2, HLS, cabal-install 3.18.2.0, nodejs_22, zlib
cabal update       # first run or after advancing the Hackage index-state
cabal build        # inside nix develop
```

### Running in dev
```sh
ROCHA_DEBUG=true cabal run webserver
```
`ROCHA_DEBUG=true` makes `main` spawn `npm install && npm start` (Vite watch build) concurrently with the server, so CSS/JS rebuild automatically. Config is env vars with the `ROCHA_` prefix (`ROCHA_PORT`, default 8000; `ROCHA_DEBUG`, default false).

### Fonts
At startup the server fetches the site's fonts from the private Tigris bucket and serves them same-origin under `/fonts/*` (`app/Fonts.hs`, allowlist kept in sync with `css/fonts.scss`). Config: `ROCHA_FONTS_BUCKET` (default `rocha-fonts`) and `ROCHA_FONTS_ENDPOINT` (default `https://fly.storage.tigris.dev`). Credentials come from `AWS_ACCESS_KEY_ID` / `AWS_SECRET_ACCESS_KEY`: a read-only Tigris key for the `rocha-fonts` bucket, set as Fly secrets (`fly secrets set ...`, see `DEPLOY.md`). Without them `/fonts/*` returns 404 and the CSS falls back to system fonts. No credentials or font files belong in the repo; the bucket is the only source.

### Production build
```sh
nix build          # produces a derivation with the binary + static assets
docker build -t rocha-website:production .  # build the production image with Nix
```

Local Docker builds, CI and Fly use the same `Dockerfile`. It builds the flake's `.#webserver` and `.#static` packages separately. See `DEPLOY.md` for the optional read-only build secret and deployment commands. Running `./cache` publishes artifacts to the private Cachix cache and requires a separate write token.

## Gotchas

- **`static/` is generated and gitignored.** Vite outputs `static/main.css` and `static/main.js` there (unhashed filenames configured in `vite.config.ts`, because the server does its own hashing, see below). Don't commit it; don't expect it to exist after a fresh clone — run `npm run build` first.
- **The flake selects GHC 9.14.2** for the dev shell and Docker builds. The dev shell includes cabal-install 3.18.2.0. GHC supplies `base ==4.22.1.0` and its own Cabal library. Keep `-threaded` for Warp's timer manager.
- **Cabal and Nix resolve libraries separately.** Cabal uses the Hackage `index-state` in `cabal.project`. To refresh dependencies, move the old freeze file aside and run `cabal freeze` with the pinned compiler. Recheck the scoped `http-api-data` exception when upgrading Scotty. Nix uses the Nixpkgs revision in `flake.lock`. Verify both `cabal build` and `nix build`.
- **Cache busting via content hashes**: on startup (non-debug mode), `app/Static.hs` SHA256-hashes `static/main.css` and `static/main.js` (7-char hash) and writes copies like `static/main.abc1234.css`. The `page` template in `Main.hs` looks up hashed names from a `Map FilePath Text` (original path → hashed path), falling back to `/static/main.css` when the map is empty (debug mode / error pages). If you add new hashed assets, add them to `staticFilesSources` in `runWebserver` and look them up in `page`.
- **Production smoke check.** Run `python3 test/smoke.py rocha-website:production` against the local Docker image with Python 3.11+. There is no Cabal test suite or frontend test setup. Ask before adding one.
- **`CHANGELOG.md` is a stale template** (leftover from a differently-named project). Version in the cabal file is `0.1.0.0` and unused.
- **`nix build` uses `buildNpmPackage` with a pinned `npmDepsHash`** in `flake.nix`. If you change `package.json`/`package-lock.json`, you must update that hash (replace with a fake hash to get the correct one from the build error).
- **Flake builds only see git-tracked files.** Stage new build inputs and keep the filesets in `flake.nix` in sync with the corresponding `COPY` lines in `Dockerfile`.

## Code conventions

- Haskell: 4-space indentation, `-Wall` enabled, `GHC2021`, per-module LANGUAGE pragmas (`OverloadedStrings`, `OverloadedRecordDot` + `NoFieldSelectors` so `cfg.port` works on records).
- All HTML is generated with blaze-html in `Main.hs`; there are no template files. Pages use the shared `page` shell (head/stylesheet/script) and error pages (`404`, `403`, `500`) are thrown as custom `Except` exceptions handled by `S.defaultHandler`.
- Logging goes to stderr via the tiny `Log` module (`[INFO]`, `[WARN]`, `[FATAL]` prefixes); Warp request logging via `logStdout`/`logStdoutDev` depending on debug mode.
- Frontend entry point is `js/main.ts`, which only imports `css/main.scss`; SCSS is split into `reset`/`mixins`/`fonts` modules used via `@use`.
