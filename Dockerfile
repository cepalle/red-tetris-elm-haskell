FROM node:24-slim AS client
# Elm downloads its packages itself and needs the root certificates
RUN apt-get update && apt-get install -y --no-install-recommends ca-certificates
WORKDIR /client
COPY client/package.json client/package-lock.json ./
RUN npm ci
COPY client/ ./
RUN npm run build

FROM haskell:9.10-slim-bookworm AS server
WORKDIR /server
COPY server/cabal.project server/red-tetris.cabal ./
RUN cabal update && cabal build -j2 --disable-tests --only-dependencies lib:red-tetris
COPY server/ ./
RUN cabal build --disable-tests exe:red-tetris \
 && cp "$(cabal list-bin --disable-tests exe:red-tetris)" /usr/local/bin/

FROM debian:bookworm-slim
RUN apt-get update \
 && apt-get install -y --no-install-recommends libgmp10 zlib1g \
 && rm -rf /var/lib/apt/lists/*
COPY --from=server /usr/local/bin/red-tetris /usr/local/bin/
COPY --from=client /client/dist /srv/client
ENV PORT=4433 CLIENT_DIR=/srv/client
USER nobody
EXPOSE 4433
CMD ["red-tetris"]
