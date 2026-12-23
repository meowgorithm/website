FROM nixos/nix:2.28.5 AS base
WORKDIR /src
COPY flake.nix flake.lock ./
ENV NIX_CONFIG="experimental-features = nix-command flakes"
# Keep locked flake inputs in the builder even when either source tree changes.
RUN nix flake archive --no-update-lock-file . \
    && printf '%s\n' \
        'extra-substituters = https://rocha-website.cachix.org' \
        'extra-trusted-public-keys = rocha-website.cachix.org-1:c08zd9XKVXv0MC3Rx0C1DLfrXvZFrg1Ml83149HWXxM=' \
        > /etc/nix/cachix.conf

FROM base AS server
COPY rocha.cabal LICENSE CHANGELOG.md ./
COPY server/ server/
COPY keys/christian-rocha.asc keys/christian-rocha.asc
COPY assets/img/og-background.png assets/img/og-background.png
RUN --mount=type=secret,id=CACHIX_NETRC,target=/etc/nix/netrc \
    if [ -s /etc/nix/netrc ]; then export NIX_USER_CONF_FILES=/etc/nix/cachix.conf; fi; \
    nix build .#webserver --no-update-lock-file --print-out-paths && \
    nix build --inputs-from . nixpkgs#cacert --no-update-lock-file --out-link cacert

# Preserve the absolute paths used by the ELF loader and shared libraries.
RUN set -eu; \
    test -x result/bin/webserver; \
    mkdir -p /rootfs/nix/store; \
    nix-store --query --requisites ./result > /closure; \
    nix-store --query --requisites ./cacert >> /closure; \
    xargs cp -a -t /rootfs/nix/store < /closure; \
    ln -s "$(readlink -f result)/bin/webserver" /rootfs/webserver; \
    mkdir -p /rootfs/etc/ssl/certs; \
    ln -s "$(readlink -f ./cacert)/etc/ssl/certs/ca-bundle.crt" /rootfs/etc/ssl/certs/ca-bundle.crt

FROM base AS assets
COPY package.json package-lock.json vite.config.js elm.json ./
COPY assets/ assets/
COPY frontend/ frontend/
COPY public/ public/
RUN --mount=type=secret,id=CACHIX_NETRC,target=/etc/nix/netrc \
    if [ -s /etc/nix/netrc ]; then export NIX_USER_CONF_FILES=/etc/nix/cachix.conf; fi; \
    nix build .#static --no-update-lock-file --print-out-paths
# The server creates content-hashed copies at startup.
RUN mkdir -p /app && cp -r result/static /app/static \
    && chmod u+w /app/static && chown 10001:10001 /app/static

FROM scratch
COPY --from=server /rootfs/ /
COPY --from=assets /app/ /app/
# The scratch image has no CA bundle; give TLS clients a trust store.
ENV SSL_CERT_FILE=/etc/ssl/certs/ca-bundle.crt
WORKDIR /app
USER 10001:10001
EXPOSE 8000
CMD ["/webserver"]
