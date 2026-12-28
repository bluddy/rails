#!/usr/bin/env bash
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
ROOT_DIR="$(cd "${SCRIPT_DIR}/../.." && pwd)"

EXE_PATH="${1:-${ROOT_DIR}/_build/default/src/rails_run.exe}"
VERSION="${2:-dev}"
ARCH="${3:-arm64}"
OUTPUT_ZIP="${4:-rails-${VERSION}-macos-${ARCH}.zip}"
LAUNCHER_PATH="${5:-${ROOT_DIR}/_build/default/src/launcher/rails_launcher.exe}"

STAGE_DIR="${ROOT_DIR}/stage-macos"
rm -rf "$STAGE_DIR"
APP_DIR="$STAGE_DIR/Rails.app"
CONTENTS="$APP_DIR/Contents"
MACOS_DIR="$CONTENTS/MacOS"
RESOURCES_DIR="$CONTENTS/Resources"
FRAMEWORKS_DIR="$CONTENTS/Frameworks"

mkdir -p "$MACOS_DIR" "$RESOURCES_DIR/data" "$FRAMEWORKS_DIR"

echo "==> Preparing macOS App Bundle..."
cp "$EXE_PATH" "$MACOS_DIR/rails"
chmod +x "$MACOS_DIR/rails"
if [ -f "$LAUNCHER_PATH" ]; then
    cp "$LAUNCHER_PATH" "$MACOS_DIR/rails-launcher"
    chmod +x "$MACOS_DIR/rails-launcher"
    BOGUE_SHARE=""
    if command -v opam >/dev/null 2>&1; then
        OPAM_SHARE="$(opam var share 2>/dev/null || true)"
        if [ -n "$OPAM_SHARE" ] && [ -d "$OPAM_SHARE/bogue/themes" ]; then
            BOGUE_SHARE="$OPAM_SHARE/bogue/themes"
        fi
    fi
    if [ -n "$BOGUE_SHARE" ]; then
        echo "==> Bundling Bogue themes from $BOGUE_SHARE"
        mkdir -p "$RESOURCES_DIR/bogue/themes/common/font-awesome-4.6.3/fonts" \
                 "$RESOURCES_DIR/bogue/themes/common/font-awesome-4.6.3/less"
        cp -r "$BOGUE_SHARE/default" "$RESOURCES_DIR/bogue/themes/"
        cp -r "$BOGUE_SHARE/common/fonts" "$RESOURCES_DIR/bogue/themes/common/"
        cp "$BOGUE_SHARE/common/font-awesome-4.6.3/fonts/fontawesome-webfont.ttf" \
           "$RESOURCES_DIR/bogue/themes/common/font-awesome-4.6.3/fonts/"
        cp "$BOGUE_SHARE/common/font-awesome-4.6.3/less/variables.less" \
           "$RESOURCES_DIR/bogue/themes/common/font-awesome-4.6.3/less/"
    else
        echo "WARNING: Could not find Bogue themes directory; rails-launcher may fail to start." >&2
    fi
fi

cp -r "${ROOT_DIR}/shaders" "$RESOURCES_DIR/"
if [ -d "${ROOT_DIR}/sound" ]; then cp -r "${ROOT_DIR}/sound" "$RESOURCES_DIR/"; fi
if [ -d "${ROOT_DIR}/music" ]; then cp -r "${ROOT_DIR}/music" "$RESOURCES_DIR/"; fi

if [ -f "${ROOT_DIR}/data/FONTS.RR" ]; then
    cp "${ROOT_DIR}/data/FONTS.RR" "$RESOURCES_DIR/data/"
fi
if [ -f "${ROOT_DIR}/data/SPRITES_extra.png" ]; then
    cp "${ROOT_DIR}/data/SPRITES_extra.png" "$RESOURCES_DIR/data/"
fi
if [ -f "${ROOT_DIR}/data/TRACKS_extra.png" ]; then
    cp "${ROOT_DIR}/data/TRACKS_extra.png" "$RESOURCES_DIR/data/"
fi

cp "${ROOT_DIR}/packaging/PUT_ORIGINAL_GAME_FILES_HERE.txt" "$RESOURCES_DIR/data/"
cp "${ROOT_DIR}/packaging/README_RELEASE.txt" "$STAGE_DIR/README.txt"

# Info.plist
cat << EOF > "$CONTENTS/Info.plist"
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
    <key>CFBundleDevelopmentRegion</key>
    <string>en</string>
    <key>CFBundleExecutable</key>
    <string>rails</string>
    <key>CFBundleIdentifier</key>
    <string>org.bluddy.rails</string>
    <key>CFBundleInfoDictionaryVersion</key>
    <string>6.0</string>
    <key>CFBundleName</key>
    <string>Railroad Tycoon</string>
    <key>CFBundlePackageType</key>
    <string>APPL</string>
    <key>CFBundleShortVersionString</key>
    <string>${VERSION}</string>
    <key>CFBundleVersion</key>
    <string>${VERSION}</string>
    <key>CFBundleIconFile</key>
    <string>rails.icns</string>
    <key>LSMinimumSystemVersion</key>
    <string>11.0</string>
    <key>NSHighResolutionCapable</key>
    <true/>
</dict>
</plist>
EOF

if [ -f "${ROOT_DIR}/packaging/rails.icns" ]; then
    cp "${ROOT_DIR}/packaging/rails.icns" "$RESOURCES_DIR/rails.icns"
fi
if [ -f "${ROOT_DIR}/packaging/rails.png" ]; then
    cp "${ROOT_DIR}/packaging/rails.png" "$RESOURCES_DIR/rails.png"
fi

# Copy and fix dylibs if running on macOS with dylibbundler or Homebrew
if command -v dylibbundler >/dev/null 2>&1; then
    echo "==> Bundling dynamic libraries using dylibbundler..."
    dylibbundler -od -b -x "$MACOS_DIR/rails" -d "$FRAMEWORKS_DIR" -p "@executable_path/../Frameworks"
    if [ -f "$MACOS_DIR/rails-launcher" ]; then
        dylibbundler -od -b -x "$MACOS_DIR/rails-launcher" -d "$FRAMEWORKS_DIR" -p "@executable_path/../Frameworks"
    fi
elif command -v otool >/dev/null 2>&1; then
    echo "==> Collecting Homebrew dylibs manually..."
    for bin in "$MACOS_DIR/rails" "$MACOS_DIR/rails-launcher"; do
        [ -f "$bin" ] || continue
        for dylib in $(otool -L "$bin" | awk '{print $1}' | grep -E '(SDL2|SDL2_mixer|SDL2_ttf|SDL2_image)'); do
            if [ -f "$dylib" ]; then
                base=$(basename "$dylib")
                if [ ! -f "$FRAMEWORKS_DIR/$base" ]; then
                    cp "$dylib" "$FRAMEWORKS_DIR/"
                fi
                install_name_tool -change "$dylib" "@executable_path/../Frameworks/$base" "$bin"
            fi
        done
    done
fi

echo "==> Creating macOS release archive: $OUTPUT_ZIP..."
(cd "$STAGE_DIR" && zip -r -q "${ROOT_DIR}/${OUTPUT_ZIP}" .)
rm -rf "$STAGE_DIR"
echo "==> macOS release created: ${OUTPUT_ZIP}"
