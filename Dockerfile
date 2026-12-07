FROM haskell:9.12.2-bookworm AS build
ENV CABAL_DIR="/root/.cabal"
RUN mkdir /opt/build
WORKDIR /opt/build

RUN cabal update

# Pre-build the heavy libraries notebooks pull in via `-- cabal:` into the
# shared cabal store (copied to the runtime image below) so those cells start
# fast. Kept above COPY ./sabela.cabal so source/cabal edits never re-trigger it.
RUN mkdir -p /opt/warm \
  && printf 'cabal-version: 3.0\nname: warm\nversion: 0\nlibrary\n  default-language: Haskell2010\n  build-depends: dataframe ==2.3.0.0, granite\n' > /opt/warm/warm.cabal \
  && cd /opt/warm \
  && cabal update \
  && cabal build --only-dependencies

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

# ---------- Runtime ----------
FROM haskell:9.12.2-bookworm

RUN apt-get update && apt-get install -y --no-install-recommends \
  python3 \
  python3-venv \
  curl \
  && rm -rf /var/lib/apt/lists/*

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

# The sabela-notebook support library (Sabela.Notebook.*) is not yet on Hackage,
# so ship its source and point SABELA_LOCAL_PACKAGES at it; each notebook's
# repl-project then resolves it as a local package. base-only, so it builds fast.
COPY --from=build /opt/build/sabela-notebook /opt/sabela/sabela-notebook

ENV CABAL_DIR="/root/.cabal"
ENV SABELA_LOCAL_PACKAGES="/opt/sabela/sabela-notebook"

# Entrypoint script prepends EFS tool paths to PATH at runtime
# (avoids hardcoding PATH in task definition, which broke GHC discovery)
COPY <<'SCRIPT' /opt/bin/start.sh
#!/bin/sh
# Add EFS-mounted tools to PATH if they exist
[ -d "/mnt/sabela/python/venv/bin" ] && export PATH="/mnt/sabela/python/venv/bin:$PATH"

# If a user work directory is specified (3rd arg = sabela's 2nd arg), set it up
WORKDIR="${3:-.}"
if echo "$WORKDIR" | grep -q "^/mnt/sabela/users/"; then
  mkdir -p "$WORKDIR"
  # Copy examples into user dir if not already there
  if [ ! -d "$WORKDIR/examples" ]; then
    cp -r /opt/sabela/examples "$WORKDIR/examples"
  fi
fi

exec "$@"
SCRIPT
RUN chmod +x /opt/bin/start.sh

ENTRYPOINT ["/opt/bin/start.sh"]
CMD ["/opt/bin/sabela", "3000", "."]
