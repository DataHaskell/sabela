FROM haskell:9.12.2-bookworm AS build
ENV CABAL_DIR="/root/.cabal"
RUN mkdir /opt/build
WORKDIR /opt/build

RUN cabal update

COPY ./sabela.cabal /opt/build/

# Refresh the package index here (the earlier `cabal update` layer is cached and
# can predate a recent dependency release, e.g. a scripths bump). This keeps the
# slow warm layer above cached while resolving sabela's deps against a fresh index.
RUN cabal update && cabal build --only-dependencies

COPY . /opt/build

RUN mkdir -p /opt/bin \
  && cabal build exe:sabela \
  && cp "$(cabal list-bin sabela)" /opt/bin/sabela \
  && strip /opt/bin/sabela

# Pre-build starter/guest libraries into /root/.cabal/store so offline
# (--internal sabela-guest-net) guest sandboxes and new notebooks have them immediately.
RUN cd /tmp && cabal install --lib --enable-shared --package-env=/tmp/preinstalled.env \
  dataframe dataframe-sql granite vector text \
  && rm -f /tmp/preinstalled.env

# ---------- Runtime ----------
FROM haskell:9.12.2-bookworm

RUN apt-get update && apt-get install -y --no-install-recommends \
  python3 \
  python3-venv \
  curl \
  ca-certificates \
  && rm -rf /var/lib/apt/lists/*

# Pre-install common ADBC drivers system-wide (/etc/adbc/drivers) so dataframe-sql
# works out of the box without users hitting read-only VIRTUAL_ENV mounts.
RUN curl -LsSf https://dbc.columnar.tech/install.sh | sh \
  && for drv in sqlite postgresql bigquery duckdb snowflake flightsql; do \
       /root/.local/bin/dbc install --level system "$drv"; \
     done \
  && cp /root/.local/bin/dbc /usr/local/bin/dbc \
  && rm -rf /root/.local/bin/dbc

# ---------- Assemble final image ----------
WORKDIR /opt/sabela

# Copy compiled binary
COPY --from=build /opt/bin/sabela /opt/bin/sabela

# Copy pre-built cabal store and package index from build stage
COPY --from=build /root/.cabal/store /root/.cabal/store
COPY --from=build /root/.cabal/packages /root/.cabal/packages

# Copy static assets
COPY --from=build /opt/build/static/ /opt/sabela/static/
COPY --from=build /opt/build/display/ /opt/sabela/display/

COPY ./examples /opt/sabela/examples/

# Install sabela-notebook once into GHC's global package DB (depends only on
# GHC boot packages) so notebooks never recompile its 27 modules locally.
COPY --from=build /opt/build/sabela-notebook /opt/sabela/sabela-notebook
RUN cd /opt/sabela/sabela-notebook \
  && printf 'import Distribution.Simple\nmain = defaultMain\n' > Setup.hs \
  && runghc Setup.hs configure --global --enable-shared --ghc-option=-haddock \
  && runghc Setup.hs build \
  && runghc Setup.hs copy \
  && runghc Setup.hs register \
  && rm -rf /opt/sabela/sabela-notebook/dist /opt/sabela/sabela-notebook/Setup.hs

ENV CABAL_DIR="/root/.cabal"

# Entrypoint script prepends EFS tool paths to PATH at runtime
# (avoids hardcoding PATH in task definition, which broke GHC discovery)
COPY <<'SCRIPT' /opt/bin/start.sh
#!/bin/sh
# Add EFS-mounted tools to PATH if they exist
[ -d "/mnt/sabela/python/venv/bin" ] && export PATH="/mnt/sabela/python/venv/bin:$PATH"

# If a user work directory is specified (3rd arg = sabela's 2nd arg), set it up
WORKDIR="${3:-.}"
if echo "$WORKDIR" | grep -qE "^/mnt/sabela/(users|guests)/"; then
  mkdir -p "$WORKDIR"
  # Copy examples into user/guest dir if not already there
  if [ ! -d "$WORKDIR/examples" ]; then
    cp -r /opt/sabela/examples "$WORKDIR/examples"
  fi
fi

exec "$@"
SCRIPT
RUN chmod +x /opt/bin/start.sh

ENTRYPOINT ["/opt/bin/start.sh"]
CMD ["/opt/bin/sabela", "3000", "."]
