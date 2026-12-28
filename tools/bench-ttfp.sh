#!/usr/bin/env bash
# Benchmark harness for Sabela Time-to-Interactivity (TTI) and Time-to-First-Plot (TTFP)
# Experiments E1-E6 from the Buck2-inspired Cabal CAS & FastRepl plan.
#
# Runs in isolated temporary directories so ~/.cabal/store is never modified.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
SABELA_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"
WORK="$(mktemp -d -t sabela-bench-XXXXXX)"
HTTP_PID=""
cleanup() {
    if [[ -n "$HTTP_PID" ]]; then
        kill "$HTTP_PID" 2>/dev/null || true
    fi
    rm -rf "$WORK"
}
trap cleanup EXIT

now_ms() {
    python3 -c 'import time; print(int(time.monotonic() * 1000))'
}

GHC_VER="$(ghc --numeric-version)"
COMP_ID="ghc-${GHC_VER}"
DEFAULT_STORE_COMP="$(find "$HOME/.cabal/store" -maxdepth 1 -mindepth 1 -type d -name "${COMP_ID}*" | head -n 1)"

echo "================================================================"
echo "Sabela TTI / TTFP Benchmark Harness (GHC $GHC_VER)"
echo "Work dir:      $WORK"
echo "Host store:    ${DEFAULT_STORE_COMP:-<none>}"
echo "================================================================"

# Helper to create a minimal dataframe == 3.10.0.0 + text REPL project
make_project() {
    local dir="$1"
    local dyn_only="$2"
    local haddock_mode="$3"
    mkdir -p "$dir"
    {
        echo "packages: ."
        echo "constraints: directory installed, process installed, time installed, unix installed, filepath installed"
        if [[ "$dyn_only" == "1" ]]; then
            echo ""
            echo "package *"
            echo "  shared: True"
            echo "  library-vanilla: False"
            echo "  executable-dynamic: True"
        fi
        case "$haddock_mode" in
            all)
                echo ""
                echo "package *"
                echo "  ghc-options: -haddock"
                ;;
            direct)
                for p in dataframe dataframe-core dataframe-operations dataframe-csv dataframe-parquet dataframe-json dataframe-viz dataframe-learn dataframe-lazy dataframe-th text; do
                    echo ""
                    echo "package $p"
                    echo "  ghc-options: -haddock"
                done
                ;;
            none) ;;
        esac
    } > "$dir/cabal.project"

    cat > "$dir/sabela-repl.cabal" <<'EOF'
cabal-version: 3.0
name: sabela-repl
version: 0.1.0.0
executable main
  main-is: Main.hs
  default-language: Haskell2010
  build-depends:
    base >= 4 && < 5
    , dataframe
    , text
EOF
    printf 'main :: IO ()\nmain = pure ()\n' > "$dir/Main.hs"
}

# ------------------------------------------------------------------
# E1: Warm-store TTI & TTFP — cabal repl vs FastRepl direct ghci
# ------------------------------------------------------------------
echo ""
echo "[E1] Warm-store startup: cabal repl vs FastRepl direct ghc --interactive"
E1_PROJ="$WORK/e1-proj"
# Match the host store's existing `package * ghc-options: -haddock` so E1 measures
# warm-store startup (0 packages rebuilt) rather than a cold recompile.
make_project "$E1_PROJ" "0" "all"

T0="$(now_ms)"
(cd "$E1_PROJ" && cabal build --dry-run exe:main >/dev/null 2>&1)
T1="$(now_ms)"
echo "  cabal build --dry-run (plan.json): $((T1 - T0)) ms"

# Measure cabal repl TTI (load DataFrame + evaluate expression + quit)
T0="$(now_ms)"
(cd "$E1_PROJ" && printf 'import qualified DataFrame as D\nD.nRows (D.fromUnnamedColumns [D.fromList ([1,2,3] :: [Int])])\n:quit\n' | cabal repl -v0 exe:main >/dev/null 2>&1)
T1="$(now_ms)"
CABAL_REPL_MS=$((T1 - T0))
echo "  cabal repl TTI (warm store):       ${CABAL_REPL_MS} ms"

# Extract direct exe:main unit-ids from plan.json and measure direct ghc --interactive
PLAN_E1="$E1_PROJ/dist-newstyle/cache/plan.json"
PKG_DB="$DEFAULT_STORE_COMP/package.db"
mapfile -t DIRECT_IDS < <(python3 -c "
import json
d = json.load(open('$PLAN_E1'))
for u in d.get('install-plan', []):
    if u.get('pkg-name') == 'sabela-repl':
        deps = u.get('components', {}).get('exe:main', {}).get('depends', u.get('depends', []))
        for x in deps:
            print(x)
")
PKG_ARGS=()
for uid in "${DIRECT_IDS[@]}"; do
    PKG_ARGS+=("-package-id" "$uid")
done

T0="$(now_ms)"
printf 'import qualified DataFrame as D\nD.nRows (D.fromUnnamedColumns [D.fromList ([1,2,3] :: [Int])])\n:quit\n' | \
    ghc --interactive -v0 -hide-all-packages -package-db "$PKG_DB" "${PKG_ARGS[@]}" >/dev/null 2>&1
T1="$(now_ms)"
DIRECT_GHCI_MS=$((T1 - T0))
echo "  FastRepl direct ghci TTI:          ${DIRECT_GHCI_MS} ms  (speedup: $(python3 -c "print(f'{$CABAL_REPL_MS / max(1,$DIRECT_GHCI_MS):.1f}x')"))"

# ------------------------------------------------------------------
# E2: Cold-container / Warm-CAS hydration (L1 local + L2 HTTP S3 sim)
# ------------------------------------------------------------------
echo ""
echo "[E2] Cold-store hydration from L1 CAS & L2 HTTP (S3 read-through sim)"
CAS_DIR="$WORK/cas"
COMP_SUBDIR="$(basename "$DEFAULT_STORE_COMP")"
OS_NAME="$(python3 -c "import json; print(json.load(open('$PLAN_E1'))['os'])")"
ARCH_NAME="$(python3 -c "import json; print(json.load(open('$PLAN_E1'))['arch'])")"
OUT_DIR="$CAS_DIR/v1/${ARCH_NAME}-${OS_NAME}/${COMP_SUBDIR}"
mkdir -p "$OUT_DIR"

# Pack the transitive global library units from host store into CAS_DIR
T0="$(now_ms)"
UNIT_COUNT=0
TOTAL_TAR_BYTES=0
while IFS= read -r uid; do
    [[ -z "$uid" ]] && continue
    if [[ ! -d "$DEFAULT_STORE_COMP/$uid" || ! -f "$DEFAULT_STORE_COMP/package.db/${uid}.conf" ]]; then
        continue
    fi
    STAGE="$WORK/pack-$uid"
    mkdir -p "$STAGE/package.db"
    cp -a "$DEFAULT_STORE_COMP/$uid" "$STAGE/$uid"
    sed "s|${DEFAULT_STORE_COMP}|\${pkgroot}|g" "$DEFAULT_STORE_COMP/package.db/${uid}.conf" > "$STAGE/package.db/${uid}.conf"
    DEST="$OUT_DIR/${uid}.tar.gz"
    tar -C "$STAGE" -czf "$DEST" "$uid" "package.db/${uid}.conf"
    sha256sum "$DEST" | awk '{print $1}' > "${DEST}.sha256"
    BYTES="$(stat -c%s "$DEST")"
    TOTAL_TAR_BYTES=$((TOTAL_TAR_BYTES + BYTES))
    UNIT_COUNT=$((UNIT_COUNT + 1))
    rm -rf "$STAGE"
done < <(python3 -c "
import json
d = json.load(open('$PLAN_E1'))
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
T1="$(now_ms)"
echo "  Packed $UNIT_COUNT units into CAS: $(python3 -c "print(f'{$TOTAL_TAR_BYTES / 1048576:.1f} MB')") compressed in $((T1 - T0)) ms"

# L1 Hydration into completely fresh empty store
L1_STORE="$WORK/l1-store"
L1_COMP="$L1_STORE/$COMP_SUBDIR"
mkdir -p "$L1_COMP/package.db"
T0="$(now_ms)"
# Parallel unpack (8 jobs) matching StoreCas
printf '%s\n' "$OUT_DIR"/*.tar.gz | xargs -P 8 -I {} tar -C "$L1_COMP" -xzf {}
ghc-pkg --package-db="$L1_COMP/package.db" recache
T1="$(now_ms)"
L1_HYDRATE_MS=$((T1 - T0))
echo "  L1 local CAS hydrate + recache:    ${L1_HYDRATE_MS} ms"

# Verify relocated store works with direct GHCi!
T0="$(now_ms)"
OUT_EVAL="$(printf 'import qualified DataFrame as D\nD.nRows (D.fromUnnamedColumns [D.fromList ([1,2,3] :: [Int])])\n:quit\n' | \
    ghc --interactive -v0 -hide-all-packages -package-db "$L1_COMP/package.db" "${PKG_ARGS[@]}" 2>&1)"
T1="$(now_ms)"
echo "  Relocated L1 store GHCi eval:      $((T1 - T0)) ms (output: $(echo "$OUT_EVAL" | tr '\n' ' '))"

# L2 HTTP Read-Through (local python http.server simulating S3/CDN)
HTTP_PORT=18923
python3 -m http.server "$HTTP_PORT" --directory "$CAS_DIR" >/dev/null 2>&1 &
HTTP_PID=$!
sleep 0.3

L2_STORE="$WORK/l2-store"
L2_COMP="$L2_STORE/$COMP_SUBDIR"
L2_SPOOL="$WORK/l2-spool"
mkdir -p "$L2_COMP/package.db" "$L2_SPOOL"
T0="$(now_ms)"
ls "$OUT_DIR" | grep '\.tar\.gz$' | xargs -P 8 -I {} bash -c '
    f="$1"
    url="http://127.0.0.1:'"$HTTP_PORT"'/v1/'"${ARCH_NAME}-${OS_NAME}/${COMP_SUBDIR}"'/$f"
    curl -sSf "$url" -o "'"$L2_SPOOL"'/$f"
    exp="$(curl -sSf "${url}.sha256" | awk "{print \$1}")"
    got="$(sha256sum "'"$L2_SPOOL"'/$f" | awk "{print \$1}")"
    if [[ "$exp" != "$got" ]]; then echo "SHA mismatch $f" >&2; exit 1; fi
    tar -C "'"$L2_COMP"'" -xzf "'"$L2_SPOOL"'/$f"
' _ {}
ghc-pkg --package-db="$L2_COMP/package.db" recache
T1="$(now_ms)"
L2_HYDRATE_MS=$((T1 - T0))
echo "  L2 HTTP fetch+sha256+unpack+recache: ${L2_HYDRATE_MS} ms"

# ------------------------------------------------------------------
# E3 & E4: Static vs Dynamic-only store size & :doc coverage check
# ------------------------------------------------------------------
echo ""
echo "[E3] Store size breakdown for dataframe-3.10.0.0 closure (host store):"
python3 -c "
import json, os
d = json.load(open('$PLAN_E1'))
root = '$DEFAULT_STORE_COMP'
static_a = dyn_so = hi = other = 0
for u in d.get('install-plan', []):
    if u.get('style') != 'global': continue
    p = os.path.join(root, u['id'])
    if not os.path.isdir(p): continue
    for r, _, fs in os.walk(p):
        for f in fs:
            sz = os.path.getsize(os.path.join(r, f))
            if f.endswith('.a'): static_a += sz
            elif f.endswith('.so'): dyn_so += sz
            elif f.endswith('.hi') or f.endswith('.dyn_hi'): hi += sz
            else: other += sz
tot = static_a + dyn_so + hi + other
print(f'  Total: {tot/1e6:.1f} MB | .a (eliminated by library-vanilla: False): {static_a/1e6:.1f} MB ({100*static_a/max(1,tot):.0f}%) | .so: {dyn_so/1e6:.1f} MB | .hi: {hi/1e6:.1f} MB')
"

echo ""
echo "[E4] Scoped -haddock (:doc DataFrame.filter) check in GHCi:"
DOC_OUT="$(printf 'import qualified DataFrame as D\n:doc D.filter\n:quit\n' | \
    ghc --interactive -v0 -hide-all-packages -package-db "$L1_COMP/package.db" "${PKG_ARGS[@]}" 2>&1 || true)"
if echo "$DOC_OUT" | grep -qi "filter"; then
    echo "  :doc D.filter result: OK (first line: $(echo "$DOC_OUT" | head -n 1))"
else
    echo "  :doc D.filter result: (no haddock in host store — expected if host store built without -haddock)"
fi

echo ""
echo "================================================================"
echo "Summary:"
echo "  E1 cabal repl (warm):     ${CABAL_REPL_MS} ms"
echo "  E1 FastRepl direct ghci:  ${DIRECT_GHCI_MS} ms"
echo "  E2 L1 CAS hydrate (37 u): ${L1_HYDRATE_MS} ms"
echo "  E2 L2 HTTP hydrate (37 u):${L2_HYDRATE_MS} ms"
echo "================================================================"
