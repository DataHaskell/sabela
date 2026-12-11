#!/usr/bin/env bash
# Seed Sabela's Buck2-style Cabal store CAS (L1 directory + optional L2 S3 bucket)
# for a set of packages using Sabela's exact ProjectBuildPolicy flags so unit-id
# hashes match user notebooks.
#
# Usage:
#   ./tools/seed-cas.sh [--cas-dir /mnt/sabela/cabal-cas] [--s3-uri s3://bucket/cabal-cas] \
#                       [--index-state 2026-12-11T01:00:00Z] [--store-dir /tmp/sabela-seed-store] \
#                       [pkg1 pkg2 ...]
set -euo pipefail

CAS_DIR="${SABELA_CABAL_CAS_DIR:-/mnt/sabela/cabal-cas}"
S3_URI="${SABELA_CABAL_CAS_S3_URI:-}"
INDEX_STATE="${SABELA_INDEX_STATE:-}"
DYNAMIC_ONLY="${SABELA_DYNAMIC_ONLY:-1}"
HADDOCK_SCOPE="${SABELA_HADDOCK_SCOPE:-direct}"
STORE_DIR=""
PKGS=()

while [[ $# -gt 0 ]]; do
    case "$1" in
        --cas-dir) CAS_DIR="$2"; shift 2 ;;
        --s3-uri) S3_URI="$2"; shift 2 ;;
        --index-state) INDEX_STATE="$2"; shift 2 ;;
        --store-dir) STORE_DIR="$2"; shift 2 ;;
        --dynamic-only) DYNAMIC_ONLY="$2"; shift 2 ;;
        --haddock-scope) HADDOCK_SCOPE="$2"; shift 2 ;;
        -h|--help)
            sed -n '2,10p' "$0"
            exit 0
            ;;
        *) PKGS+=("$1"); shift ;;
    esac
done

if [[ ${#PKGS[@]} -eq 0 ]]; then
    PKGS=(
        "dataframe"
        "text"
        "bytestring"
        "vector"
        "containers"
        "aeson"
        "scientific"
        "time"
        "random"
    )
fi

WORK="$(mktemp -d -t sabela-seed-XXXXXX)"
trap 'rm -rf "$WORK"' EXIT

if [[ -z "$STORE_DIR" ]]; then
    STORE_DIR="$WORK/store"
fi
mkdir -p "$STORE_DIR" "$CAS_DIR"

# Build cabal.project matching Sabela.Session.Project.renderProjectTail
{
    echo "packages: ."
    if [[ -n "$INDEX_STATE" && "$INDEX_STATE" != "none" && "$INDEX_STATE" != "head" ]]; then
        echo ""
        echo "index-state: $INDEX_STATE"
    fi
    if [[ "$DYNAMIC_ONLY" != "0" && "$DYNAMIC_ONLY" != "false" ]]; then
        echo ""
        echo "package *"
        echo "  shared: True"
        echo "  library-vanilla: False"
        echo "  executable-dynamic: True"
    fi
    case "$HADDOCK_SCOPE" in
        all)
            echo ""
            echo "package *"
            echo "  ghc-options: -haddock"
            ;;
        none) ;;
        *)
            for p in "${PKGS[@]}"; do
                name="$(echo "$p" | awk '{print $1}')"
                echo ""
                echo "package $name"
                echo "  ghc-options: -haddock"
                if [[ "$name" == "dataframe" ]]; then
                    for sat in dataframe-core dataframe-operations dataframe-csv dataframe-parquet dataframe-json dataframe-viz dataframe-learn dataframe-lazy dataframe-th; do
                        echo ""
                        echo "package $sat"
                        echo "  ghc-options: -haddock"
                    done
                fi
            done
            ;;
    esac
} > "$WORK/cabal.project"

# Build sabela-repl.cabal
{
    echo "cabal-version: 3.0"
    echo "name: sabela-repl"
    echo "version: 0.1.0.0"
    echo "executable main"
    echo "  main-is: Main.hs"
    echo "  default-language: Haskell2010"
    echo "  build-depends:"
    echo "    base >= 4 && < 5"
    for p in "${PKGS[@]}"; do
        echo "    , $p"
    done
} > "$WORK/sabela-repl.cabal"

printf 'main :: IO ()\nmain = pure ()\n' > "$WORK/Main.hs"

echo "[seed-cas] Building dependencies in $STORE_DIR ..."
(cd "$WORK" && cabal --store-dir="$STORE_DIR" build --only-dependencies exe:main)

PLAN="$WORK/dist-newstyle/cache/plan.json"
if [[ ! -f "$PLAN" ]]; then
    echo "[seed-cas] ERROR: plan.json not found at $PLAN" >&2
    exit 1
fi

COMP_ID="$(python3 -c "import json; d=json.load(open('$PLAN')); print(d['compiler-id'])")"
OS_NAME="$(python3 -c "import json; d=json.load(open('$PLAN')); print(d['os'])")"
ARCH_NAME="$(python3 -c "import json; d=json.load(open('$PLAN')); print(d['arch'])")"
STORE_COMP_DIR="$(find "$STORE_DIR" -maxdepth 1 -mindepth 1 -type d -name "${COMP_ID}*" | head -n 1)"

if [[ -z "$STORE_COMP_DIR" ]]; then
    echo "[seed-cas] ERROR: could not locate compiler dir under $STORE_DIR for $COMP_ID" >&2
    exit 1
fi

COMP_SUBDIR="$(basename "$STORE_COMP_DIR")"
OUT_DIR="$CAS_DIR/v1/${ARCH_NAME}-${OS_NAME}/${COMP_SUBDIR}"
mkdir -p "$OUT_DIR"

echo "[seed-cas] Packing global units from $STORE_COMP_DIR into $OUT_DIR ..."
PACKED=0
SKIPPED=0
while IFS= read -r uid; do
    [[ -z "$uid" ]] && continue
    if [[ ! -d "$STORE_COMP_DIR/$uid" || ! -f "$STORE_COMP_DIR/package.db/${uid}.conf" ]]; then
        continue
    fi
    DEST="$OUT_DIR/${uid}.tar.gz"
    if [[ -f "$DEST" ]]; then
        SKIPPED=$((SKIPPED + 1))
        continue
    fi
    STAGE="$WORK/pack-$uid"
    mkdir -p "$STAGE/package.db"
    cp -a "$STORE_COMP_DIR/$uid" "$STAGE/$uid"
    sed "s|${STORE_COMP_DIR}|\${pkgroot}|g" "$STORE_COMP_DIR/package.db/${uid}.conf" > "$STAGE/package.db/${uid}.conf"
    TMP_TAR="${DEST}.tmp-$$"
    tar -C "$STAGE" -czf "$TMP_TAR" "$uid" "package.db/${uid}.conf"
    mv "$TMP_TAR" "$DEST"
    sha256sum "$DEST" | awk '{print $1}' > "${DEST}.sha256"
    rm -rf "$STAGE"
    PACKED=$((PACKED + 1))
done < <(python3 -c "
import json
d = json.load(open('$PLAN'))
umap = {u['id']: u for u in d.get('install-plan', []) if u.get('id')}
roots = []
for u in d.get('install-plan', []):
    if u.get('pkg-name') == 'sabela-repl':
        roots.extend(u.get('components', {}).get('exe:main', {}).get('depends', u.get('depends', [])))
seen, stack = set(), list(roots)
while stack:
    x = stack.pop()
    if x in seen: continue
    seen.add(x)
    u = umap.get(x)
    if u: stack.extend(u.get('depends', []))
for x in sorted(seen):
    u = umap.get(x, {})
    if u.get('style') == 'global' and u.get('type') != 'pre-existing':
        print(x)
")

echo "[seed-cas] Done: packed=$PACKED skipped=$SKIPPED (dir=$OUT_DIR)"

if [[ -n "$S3_URI" ]]; then
    echo "[seed-cas] Syncing $CAS_DIR/v1 -> ${S3_URI%/}/v1 ..."
    aws s3 sync "$CAS_DIR/v1" "${S3_URI%/}/v1" --only-show-errors
    echo "[seed-cas] S3 sync complete."
fi
