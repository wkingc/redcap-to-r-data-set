FROM node:22-bookworm-slim AS codex
RUN npm install --global @openai/codex@0.179.0

FROM rocker/r-ver:4.6.2
RUN apt-get update && apt-get install -y --no-install-recommends \
        git openssh-client less procps wget cmake libuv1-dev \
        libcurl4-openssl-dev libssl-dev libxml2-dev libicu-dev \
        libfontconfig1-dev libfreetype6-dev libfribidi-dev libharfbuzz-dev \
        libjpeg-dev libpng-dev libtiff-dev \
    && /rocker_scripts/install_quarto.sh 1.5.57

COPY --from=codex /usr/local/bin/node /usr/local/bin/node
COPY --from=codex /usr/local/lib/node_modules/@openai /usr/local/lib/node_modules/@openai
RUN ln -s /usr/local/lib/node_modules/@openai/codex/bin/codex.js /usr/local/bin/codex \
    && useradd --create-home --shell /bin/bash vscode
USER vscode
RUN mkdir -p /home/vscode/.cache/R/renv
