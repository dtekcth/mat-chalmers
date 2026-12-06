from haskell:9.14.1@sha256:e3770f8543907dba34cde285d487f9967c2c59cc54427d9d6ba32d827fa55263 as bin
workdir /app/user
copy *.cabal ./

run cabal v2-update && \
    cabal v2-build --dependencies-only

copy . .

run curl -sLO https://github.com/tailwindlabs/tailwindcss/releases/latest/download/tailwindcss-linux-x64 && \
    mv tailwindcss-linux-x64 tailwindcss && \
    chmod +x tailwindcss && \
    ./tailwindcss --content src/View.hs --output static/style.css --minify

run cabal v2-install --install-method copy --installdir . --overwrite-policy=always


from debian:13.8-slim@sha256:8aa5a7bf5a1955bddbe7d74fcdd0b91ab30e74362a8b73af672b0481b35b44a0
run apt-get update && apt-get install --no-install-recommends -y ca-certificates \
    && apt-get clean \
    && rm -rf /var/lib/apt/lists/*
copy --from=bin /app/user/mat-chalmers /bin/mat-chalmers
env LANG C.UTF-8
cmd /bin/mat-chalmers
expose 5007
