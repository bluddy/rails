#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT_DIR="$(cd "${SCRIPT_DIR}/../.." && pwd)"

EXE_PATH="${1:-${ROOT_DIR}/_build/default/src/rails_run.exe}"
VERSION="${2:-dev}"
OUTPUT_TAR="${3:-rails-${VERSION}-linux-x86_64.tar.gz}"
LAUNCHER_PATH="${4:-${ROOT_DIR}/_build/default/src/launcher/rails_launcher.exe}"

STAGE_DIR="${ROOT_DIR}/stage-linux"
rm -rf "$STAGE_DIR"
mkdir -p "$STAGE_DIR/rails/data"

echo "==> Preparing Linux portable package..."
cp "$EXE_PATH" "$STAGE_DIR/rails/rails"
chmod +x "$STAGE_DIR/rails/rails"
if [ -f "$LAUNCHER_PATH" ]; then
    cp "$LAUNCHER_PATH" "$STAGE_DIR/rails/rails-launcher"
    chmod +x "$STAGE_DIR/rails/rails-launcher"
    BOGUE_SHARE=""
    if command -v opam >/dev/null 2>&1; then
        OPAM_SHARE="$(opam var share 2>/dev/null || true)"
        if [ -n "$OPAM_SHARE" ] && [ -d "$OPAM_SHARE/bogue/themes" ]; then
            BOGUE_SHARE="$OPAM_SHARE/bogue/themes"
        fi
    fi
    if [ -n "$BOGUE_SHARE" ]; then
        echo "==> Bundling Bogue themes from $BOGUE_SHARE"
        mkdir -p "$STAGE_DIR/rails/bogue/themes/common/font-awesome-4.6.3/fonts" \
                 "$STAGE_DIR/rails/bogue/themes/common/font-awesome-4.6.3/less"
        cp -r "$BOGUE_SHARE/default" "$STAGE_DIR/rails/bogue/themes/"
        cp -r "$BOGUE_SHARE/common/fonts" "$STAGE_DIR/rails/bogue/themes/common/"
        cp "$BOGUE_SHARE/common/font-awesome-4.6.3/fonts/fontawesome-webfont.ttf" \
           "$STAGE_DIR/rails/bogue/themes/common/font-awesome-4.6.3/fonts/"
        cp "$BOGUE_SHARE/common/font-awesome-4.6.3/less/variables.less" \
           "$STAGE_DIR/rails/bogue/themes/common/font-awesome-4.6.3/less/"
    else
        echo "WARNING: Could not find Bogue themes directory; rails-launcher may fail to start." >&2
    fi
fi

cp -r "${ROOT_DIR}/shaders" "$STAGE_DIR/rails/"
if [ -d "${ROOT_DIR}/sound" ]; then cp -r "${ROOT_DIR}/sound" "$STAGE_DIR/rails/"; fi
if [ -d "${ROOT_DIR}/music" ]; then cp -r "${ROOT_DIR}/music" "$STAGE_DIR/rails/"; fi

if [ -f "${ROOT_DIR}/data/FONTS.RR" ]; then
    cp "${ROOT_DIR}/data/FONTS.RR" "$STAGE_DIR/rails/data/"
fi
if [ -f "${ROOT_DIR}/data/SPRITES_extra.png" ]; then
    cp "${ROOT_DIR}/data/SPRITES_extra.png" "$STAGE_DIR/rails/data/"
fi
if [ -f "${ROOT_DIR}/data/TRACKS_extra.png" ]; then
    cp "${ROOT_DIR}/data/TRACKS_extra.png" "$STAGE_DIR/rails/data/"
fi

cp "${ROOT_DIR}/packaging/PUT_ORIGINAL_GAME_FILES_HERE.txt" "$STAGE_DIR/rails/data/"
cp "${ROOT_DIR}/packaging/README_RELEASE.txt" "$STAGE_DIR/rails/README.txt"
if [ -f "${ROOT_DIR}/packaging/rails.png" ]; then
    cp "${ROOT_DIR}/packaging/rails.png" "$STAGE_DIR/rails/"
fi

tar -czf "$OUTPUT_TAR" -C "$STAGE_DIR" rails
rm -rf "$STAGE_DIR"
echo "==> Created portable tarball: $OUTPUT_TAR"
