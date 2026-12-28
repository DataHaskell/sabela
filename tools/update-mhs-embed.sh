#!/usr/bin/env bash
# Update the vendored MicroHs WASM runtime (mhs-embed.js + optional split
# mhs-embed.wasm + precompiled sabela-prelude.pkg), smoke-test Sabela.Display,
# Sabela.Picture, and Sabela.Widgets in Node, and sync into static/ and
# sabela-hub/static/.
#
# Usage:
#   # Option A: build from a local augustss/MicroHs checkout (0.18.x+, emsdk on PATH)
#   ./tools/update-mhs-embed.sh --build-from /tmp/MicroHs
#
#   # Option B: install an existing mhs-embed.js (or URL)
#   ./tools/update-mhs-embed.sh <path-or-url-to-mhs-embed.js>
set -euo pipefail

TMPDIR_WORK="$(mktemp -d /tmp/mhs-update-XXXXXX)"
trap 'rm -rf "$TMPDIR_WORK"' EXIT

SRC=""
WASM_SRC=""
PKG_SRC=""

if [ "${1:-}" = "--build-from" ] && [ -n "${2:-}" ]; then
  MHS_REPO="$2"
  echo "Building native mhs + web-mhs in $MHS_REPO ..."
  make -C "$MHS_REPO"
  MHS_BIN="$MHS_REPO/bin/mhs"

  echo "Extracting Sabela.{Display,Picture,Widgets}.hs and precompiling sabela-prelude.pkg ..."
  mkdir -p "$TMPDIR_WORK/Sabela"
  node -e '
    const fs = require("fs");
    const out = process.argv[1];
    const d = fs.readFileSync("./static/src/wasm-run/js/02b-display.js", "utf8");
    const p = fs.readFileSync("./static/src/wasm-run/js/02c-picture.js", "utf8");
    const w = fs.readFileSync("./static/src/wasm-run/js/02d-widgets.js", "utf8");
    const { SABELA_DISPLAY_HS, SABELA_PICTURE_HS, SABELA_WIDGETS_HS } = new Function(
      d + "\n" + p + "\n" + w + "\nreturn { SABELA_DISPLAY_HS, SABELA_PICTURE_HS, SABELA_WIDGETS_HS };"
    )();
    fs.writeFileSync(out + "/Sabela/Display.hs", SABELA_DISPLAY_HS);
    fs.writeFileSync(out + "/Sabela/Picture.hs", SABELA_PICTURE_HS);
    fs.writeFileSync(out + "/Sabela/Widgets.hs", SABELA_WIDGETS_HS);
  ' "$TMPDIR_WORK"

  "$MHS_BIN" -Psabela-prelude-0.1.0 -i"$TMPDIR_WORK" -o"$TMPDIR_WORK/sabela-prelude.pkg" \
    Sabela.Display Sabela.Picture Sabela.Widgets
  PKG_SRC="$TMPDIR_WORK/sabela-prelude.pkg"

  make -C "$MHS_REPO/web-mhs"
  SRC="$MHS_REPO/web-mhs/mhs-embed.js"
  if [ -f "$MHS_REPO/web-mhs/mhs-embed.wasm" ]; then
    WASM_SRC="$MHS_REPO/web-mhs/mhs-embed.wasm"
  fi
else
  SRC="${1:-}"
  if [ -z "$SRC" ]; then
    echo "usage: $0 --build-from <MicroHs-repo> | <path-or-url-to-mhs-embed.js>" >&2
    exit 2
  fi
fi

EMBED_TMP="$TMPDIR_WORK/mhs-embed.js"
if [[ "$SRC" =~ ^https?:// ]]; then
  echo "Downloading $SRC ..."
  curl -fsSL "$SRC" -o "$EMBED_TMP"
else
  cp "$SRC" "$EMBED_TMP"
fi
if [ -n "$WASM_SRC" ]; then
  cp "$WASM_SRC" "$TMPDIR_WORK/mhs-embed.wasm"
fi

echo "Smoke-testing MicroHs WASM build..."
node -e '
const fs = require("fs");
const path = require("path");
const engine = process.argv[1];
const d = fs.readFileSync("./static/src/wasm-run/js/02b-display.js", "utf8");
const p = fs.readFileSync("./static/src/wasm-run/js/02c-picture.js", "utf8");
const w = fs.readFileSync("./static/src/wasm-run/js/02d-widgets.js", "utf8");
const { SABELA_DISPLAY_HS, SABELA_PICTURE_HS, SABELA_WIDGETS_HS, parseMimeOutputs } = new Function(
  d + "\n" + p + "\n" + w + "\nreturn { SABELA_DISPLAY_HS, SABELA_PICTURE_HS, SABELA_WIDGETS_HS, parseMimeOutputs };"
)();
const mainHs = [
  "module Main where",
  "import Sabela.Display",
  "import Sabela.Picture",
  "import Sabela.Widgets",
  "main = do",
  "  display (fill blue (circle (50, 50) 20))",
  "  showWidget (slider \"x\" (10 :: Int) 0 20)",
].join("\n");
process.argv = [process.argv[0], "./this.program", "-r", "Main.hs"];
const out = [];
const push = (c) => { if (c !== null) out.push(String.fromCharCode(c)); };
const Module = {
  preRun: [function() {
    Module.FS.init(() => null, push, push);
    Module.FS.chdir("/home/web_user");
    Module.FS.mkdirTree("/home/web_user/Sabela");
    Module.FS.writeFile("/home/web_user/Sabela/Display.hs", SABELA_DISPLAY_HS);
    Module.FS.writeFile("/home/web_user/Sabela/Picture.hs", SABELA_PICTURE_HS);
    Module.FS.writeFile("/home/web_user/Sabela/Widgets.hs", SABELA_WIDGETS_HS);
    Module.FS.writeFile("/home/web_user/Main.hs", mainHs);
  }],
  print: (t) => out.push(t + "\n"),
  printErr: (t) => out.push("[err] " + t + "\n"),
};
process.on("exit", () => {
  const blocks = parseMimeOutputs(out.join("").replace(/^Warning:.*\n/m, ""));
  if (blocks.length !== 2 || blocks[0].oiMime !== "image/svg+xml" || blocks[1].oiMime !== "text/html") {
    console.error("Smoke test failed:", blocks);
    process.exit(1);
  }
  console.log("✓ Smoke test passed:", blocks.map(b => b.oiMime));
});
new Function("require","module","exports","__dirname","__filename","process","Module",
  fs.readFileSync(engine, "utf8")
)(require, {exports:{}}, {}, path.dirname(engine), engine, process, Module);
' "$EMBED_TMP"

cp "$EMBED_TMP" static/mhs-embed.js
cp "$EMBED_TMP" sabela-hub/static/mhs-embed.js
if [ -n "$WASM_SRC" ]; then
  cp "$WASM_SRC" static/mhs-embed.wasm
  cp "$WASM_SRC" sabela-hub/static/mhs-embed.wasm
fi
if [ -n "$PKG_SRC" ]; then
  cp "$PKG_SRC" static/sabela-prelude.pkg
  cp "$PKG_SRC" sabela-hub/static/sabela-prelude.pkg
fi
echo "✓ Updated static/ and sabela-hub/static/ MicroHs WASM assets"
