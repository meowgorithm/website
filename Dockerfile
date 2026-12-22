FROM debian:bookworm-slim AS server-builder
ENV LANG=C.UTF-8
RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential ca-certificates curl libffi-dev libgmp-dev libnuma-dev \
    libncurses-dev pkg-config xz-utils zlib1g-dev

# Verify the upstream releases against GHC and cabal-install SHA256SUMS.
ARG GHC_VERSION=9.14.2
ARG CABAL_VERSION=3.18.2.0
RUN set -eu; \
    arch=$(uname -m); \
    case "$arch" in \
        x86_64) \
            ghc_sha=af49b76128d1745c9c279fb2f1bbc8ee09aed4750713f7614a3e228171b9eda7; \
            cabal_sha=b4f4c83135da77cfc18ccd6056398ca714a2dad86d5f635621ffdda8f9afe587 ;; \
        aarch64) \
            ghc_sha=3560380ba4fc300ecdbf7b8dfc3b7eac8db9c46bd327e939779b72fdc87efdcb; \
            cabal_sha=e4d940131ab0b78943a4b5ce64a9ef5acc452ea849df197787eaeecb1c3bf276 ;; \
        *) echo "Unsupported architecture: $arch" >&2; exit 1 ;; \
    esac; \
    curl -fsSL --retry 3 "https://downloads.haskell.org/~ghc/$GHC_VERSION/ghc-$GHC_VERSION-$arch-deb12-linux.tar.xz" -o ghc.tar.xz; \
    curl -fsSL --retry 3 "https://downloads.haskell.org/~cabal/cabal-install-$CABAL_VERSION/cabal-install-$CABAL_VERSION-$arch-linux-unknown.tar.xz" -o cabal.tar.xz; \
    echo "$ghc_sha  ghc.tar.xz" | sha256sum -c -; \
    echo "$cabal_sha  cabal.tar.xz" | sha256sum -c -; \
    tar -xf cabal.tar.xz -C /usr/local/bin cabal; \
    mkdir /tmp/ghc; \
    tar -xf ghc.tar.xz -C /tmp/ghc --strip-components=1; \
    (cd /tmp/ghc && ./configure --prefix=/usr/local && make install); \
    rm -rf /tmp/ghc ghc.tar.xz cabal.tar.xz

WORKDIR /usr/src/app
COPY cabal.project cabal.project.freeze rocha.cabal LICENSE CHANGELOG.md ./
RUN cabal update && cabal build --only-dependencies --enable-executable-static
COPY app/ app/
RUN cabal build --enable-executable-static && cp "$(cabal list-bin exe:webserver)" /webserver


FROM node:22-alpine AS asset-builder
WORKDIR /usr/src/app
COPY package.json .
COPY package-lock.json .
RUN npm ci
COPY . .
RUN npm run build
RUN cp -r static /static


FROM alpine:3.21
COPY --from=server-builder /webserver /app/webserver
COPY --from=asset-builder /static /app/static
WORKDIR /app
CMD ["/app/webserver"]
