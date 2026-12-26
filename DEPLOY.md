# Deploy rocha-website to Fly.io

The Fly app runs in `iad` (Ashburn, Virginia). Fly redirects HTTP to HTTPS and
checks `GET /` on port 8000. The server runs as a non-root user and writes
hashed assets under `/app/static` at startup. It needs no volume.

## Create the app

Install [flyctl](https://fly.io/docs/flyctl/install/). Skip `fly apps create`
if you already own this Fly app.

```sh
fly auth login
fly apps create rocha-website
fly config validate --strict
```

## GitHub Actions

Pull requests run **Website checks** without environment secrets. The
public Nix cache is enough to build the production image. Each push to
`master` builds the image and runs the same smoke check as a pull request.
It checks the homepage, the CSS and JavaScript content hashes, and the
custom 404 page. Only after it passes does the workflow push that image
to Fly's registry and deploy its immutable digest to production.
Deployments run one at a time. There is no staging app.

In **Settings → Environments** on GitHub, restrict both environments to
the `master` branch. Secrets configured in your development workspace are
separate from GitHub environment secrets.

| GitHub environment | Secret | Purpose |
| --- | --- | --- |
| `production` | `FLY_API_TOKEN` | App-scoped deploy token for `rocha-website` |
| `production` | `CACHIX_READ_TOKEN` | Optional read-only token for `rocha-website` |
| `haskell-cache` | `CACHIX_AUTH_TOKEN` | Write token used only by **Populate Cachix** |

Generate the Fly token on a trusted machine with
`fly tokens create deploy -a rocha-website --expiry 720h`. Save the full
output, including the prefix, and rotate it before it expires in 30 days.
Keep tokens out of the checkout, build arguments and shell traces.

Run **Populate Cachix** manually on `master` to publish the current outputs.
To repeat this on dependency changes, set the GitHub repository variable
`CACHIX_WARM_ON_PUSH` to `true`. The publishing job calls `./cache` explicitly.
The image builds use separate GitHub Actions cache scopes for public and
private-cache builds and export only the final image layers.

## Deploy from a terminal

Set `CACHIX_AUTH_TOKEN` to a **read-only** token for the private cache in
this shell. To build using only the public Nix cache, omit the
`--build-secret` option.

```sh
fly deploy --remote-only --ha=false \
  --build-secret "CACHIX_NETRC=machine rocha-website.cachix.org password ${CACHIX_AUTH_TOKEN:?Set a Cachix read token}"
fly checks list
curl -fsS https://rocha-website.fly.dev/
```

Fly passes the netrc entry to BuildKit as a secret. Only the two Nix builds
mount it, at `/etc/nix/netrc`. The Dockerfile adds the cache URL and public
signing key alongside the official Nix cache. The only Fly runtime secrets
are the font credentials (see [Fonts](#fonts)).
Fly's CLI takes the expanded secret on its command line, so use a trusted
machine or isolated CI runner.

`--ha=false` starts a new app with one Machine. It can stop when idle.
For faster first requests after a quiet period, set `min_machines_running = 1`
in `fly.toml`. Check `fly logs` for startup errors.

## Fonts

At startup the server fetches the site's fonts from the private Tigris
bucket `rocha-fonts` and serves them same-origin under `/fonts/*`. Set a
**read-only** Tigris access key for that bucket as Fly secrets:

```sh
fly secrets set AWS_ACCESS_KEY_ID=... AWS_SECRET_ACCESS_KEY=...
```

Optional overrides: `ROCHA_FONTS_BUCKET` (default `rocha-fonts`) and
`ROCHA_FONTS_ENDPOINT` (default `https://fly.storage.tigris.dev`). Without
the credentials `/fonts/*` returns 404 and the CSS falls back to system
fonts, so the site still works. No credentials or font files belong in the
repo; the bucket is the only source of the font files.

## Analytics

Enable browser tracking in Spaghetti under **christianrocha.com → Setup →
JavaScript** before deploying. The HTML shell includes the public site ID
and loads `https://spaghetti-analytics.fly.dev/s.js` on the production domain.
The script counts page loads and Elm navigation. It requires no Spaghetti API key.
Open the site and check **Overview → Top pages** in Spaghetti after a few
seconds. The Fly hostname and health checks do not load the script.

## Populate Cachix

On a trusted **x86_64-linux** Nix builder with flakes and the Cachix CLI,
use a separate **write** token scoped to this cache. Supply it as
`CACHIX_AUTH_TOKEN` only in the publishing environment. Cachix signs uploads.
Running this step before deployment is optional. A missing output can be
built from source.

```sh
./cache
```

The script builds `.#packages.x86_64-linux.cache`, prints its referenced
store paths and pushes the closure rooted at `result-cache`. It includes
the server, compiled assets, Haskell libraries and npm dependency cache.
Use the same source, `flake.lock` and `npmDepsHash` as the deployment.
Only run this script for trusted revisions. Fly never publishes to Cachix.

## Check the image locally

Local builds, CI and Fly use the same `Dockerfile`. The default build uses
the public Nix cache and needs no credentials.

```sh
docker build --platform linux/amd64 -t rocha-website:production .
```

For the private cache, set the **read-only** token in the deployment shell
and use this build command instead.

```sh
CACHIX_NETRC="machine rocha-website.cachix.org password ${CACHIX_AUTH_TOKEN:?Set a Cachix read token}" \
  docker buildx build --platform linux/amd64 --progress=plain --load \
  --secret id=CACHIX_NETRC,env=CACHIX_NETRC -t rocha-website:production .
```

After either build, run the CI smoke check with Python 3.11 or later,
then start the site locally.

```sh
python3 test/smoke.py rocha-website:production
docker run --rm --platform linux/amd64 -p 127.0.0.1:3000:8000 rocha-website:production
```

Open http://localhost:3000/ and check that the stylesheet and script load.
The Dockerfile builds `.#webserver` and `.#static` independently. A CSS
edit should leave the server stage reusable, and a Haskell edit should
leave the assets stage reusable.

For evidence of a Cachix hit, compare the full paths from `./cache` with
the `copying path ... from 'https://rocha-website.cachix.org'` lines on a
fresh builder. A BuildKit `CACHED` line means that command did not run.
After rotating the token, use `--no-cache` on a trusted test build to
exercise the new credential. Check for authentication or signature warnings
even if the build completes.
