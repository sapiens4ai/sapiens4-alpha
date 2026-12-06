FROM node:24-bookworm-slim@sha256:f3690d9da7fcdea20facb2f14f08cbd0f6e442164d8b4bae44f11e850597b48f AS node
FROM haskell:9.12.2-slim-bookworm@sha256:c83dcb092fff03ab85a6febf903f7ac378983ddadda53bb6da31ea74d70546f4 AS web
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates git make gcc xz-utils pkg-config zlib1g-dev libffi-dev && rm -rf /var/lib/apt/lists/*
COPY --from=node /usr/local/bin/node /usr/local/bin/node
COPY --from=node /usr/local/lib/node_modules/npm /usr/local/lib/node_modules/npm
RUN ln -s ../lib/node_modules/npm/bin/npm-cli.js /usr/local/bin/npm
WORKDIR /app
COPY sapiens-domain.cabal ./
COPY environments/ ./environments/
COPY build/ ./build/
COPY corpora/ ./corpora/
COPY remote/ ./remote/
COPY app/ ./app/
COPY migrations/ ./migrations/
COPY submodules/append4/ ./submodules/append4/
RUN runghc build/Build.hs

FROM public.ecr.aws/amazonlinux/amazonlinux:2023@sha256:47a249649c57ca32b2d4bd5f46149383d5852610eb2c6230e33ce9c3ab8c8459 AS lambda
RUN dnf install -y gcc gcc-c++ make gmp-devel zlib-devel ncurses-devel libffi-devel xz tar gzip findutils which perl git zip binutils && dnf clean all
ENV BOOTSTRAP_HASKELL_NONINTERACTIVE=1 BOOTSTRAP_HASKELL_GHC_VERSION=9.12.2 BOOTSTRAP_HASKELL_CABAL_VERSION=recommended BOOTSTRAP_HASKELL_INSTALL_NO_STACK=1 BOOTSTRAP_HASKELL_ADJUST_BASHRC=0
RUN curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org | sh
ENV PATH=/root/.ghcup/bin:$PATH CABAL_DIR=/cache
WORKDIR /app/remote/lambda
COPY build/dependencies/cabal.project.freeze /app/build/dependencies/
COPY corpora/host/Assets.hs /app/corpora/host/
COPY corpora/state/Endpoints.hs /app/corpora/state/
COPY remote/lambda/ ./
RUN cabal update && cabal build exe:sapiens-lambda && mkdir -p /dist/lib \
 && cp "$(cabal list-bin exe:sapiens-lambda)" /dist/bootstrap && strip /dist/bootstrap \
 && cp /usr/lib64/libgmp.so.10 /dist/lib/ && ldd /dist/bootstrap
COPY --from=web /app/.build/web/app.js /app/.build/web/theme.js /app/.build/web/remote-vendor.js /dist/.build/web/
COPY --from=web /app/.build/web/remote-crypto.js /app/.build/web/voice-worklet.js /app/.build/web/sw.js /dist/.build/web/
COPY app/theme/corpora.css app/theme/remote-install.css app/theme/live.css app/theme/styles.css app/theme/sapi-theme.css /dist/app/theme/
COPY app/shell/index.html app/shell/remote.webmanifest app/shell/app-icon-180.png app/shell/app-icon-192.png /dist/app/shell/
COPY app/shell/app-icon-512.png app/shell/favicon.svg app/shell/favicon-dark.svg app/shell/ai-codex.svg /dist/app/shell/
COPY app/shell/ai-claude.svg app/shell/ai-gemini.svg app/shell/ai-kimi.svg /dist/app/shell/
COPY corpora/endpoints.json /dist/corpora/
RUN cd /dist && zip -X -r /lambda.zip . && unzip -l /lambda.zip

FROM scratch AS export
COPY --from=lambda /lambda.zip /
