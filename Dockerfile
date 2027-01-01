# Build backend
FROM fpco/stack-build:lts-23.7 as build-hs
RUN mkdir /opt/build
COPY backend /opt/build
RUN mkdir -p ~/.stack
RUN cd /opt/build && stack install --system-ghc

# Build frontend
FROM node:22 as build-elm
WORKDIR /app
COPY frontend/package.json package.json
COPY frontend/package-lock.json package-lock.json
RUN npm ci
COPY frontend/src src
COPY frontend/public public
COPY frontend/elm.json elm.json
COPY frontend/index.html index.html
COPY frontend/vite.config.js vite.config.js
RUN npm run build

# Runner
# Must match the Ubuntu release of the backend build image (22.04 for
# fpco/stack-build:lts-23.7), or the binary fails to start on an older glibc.
FROM ubuntu:22.04
# Links the published GHCR package to this repository.
LABEL org.opencontainers.image.source="https://github.com/bspaulding/sixty-three"
ENV PORT 80
EXPOSE $PORT
RUN mkdir -p /opt/app
WORKDIR /opt/app
RUN apt-get update && apt-get install -y ca-certificates libgmp-dev
COPY --from=build-hs /root/.local/bin .
COPY --from=build-elm /app/build ./frontend/build
CMD ["/opt/app/sixty-three-exe"]

