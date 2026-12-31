#!/bin/bash
# Builds Iron Meridian and its packages. All of the game is Haskell; this script only runs GHC and
# packs the results. Usage: ./build.sh STEP...
#   test               compile and run the tests with the Mac compiler
#   mac                universal app for Apple silicon and Intel (needs both Mac builds of GHC)
#   linux-native       inside a Linux system: compile ./iron-meridian there
#   windows-icon       compile the icon for the Windows program, on any system with mingw-w64
#   windows-native     inside Windows or Wine: compile IronMeridian.exe there
#   pack-linux ARCH FILE   and   pack-windows FILE     wrap a finished program for release
# GHC cannot build for another system, so each program is compiled on (or under) its own.
# GHC_MAC_ARM, GHC_MAC_INTEL, GHC (Linux) and GHC_WIN name the compilers, version 9.10 or later (tested with 9.12.5).
set -euo pipefail
cd "$(dirname "$0")"
VER=1.0.0
OUT=${BUILD_DIR:-/tmp/iron-meridian-haskell-build}
DIST=${DIST_DIR:-dist}
TOOLS=$HOME/.local/haskell
GHC_MAC_ARM=${GHC_MAC_ARM:-$TOOLS/ghc-aarch64-apple-darwin/bin/ghc}
GHC_MAC_INTEL=${GHC_MAC_INTEL:-$TOOLS/ghc-x86_64-apple-darwin/bin/ghc}
FLAGS=(-O2 -XGHC2021 -XLambdaCase -XStrictData -Wall -Wno-name-shadowing -Wno-x-partial -isrc)
# no timer signal is needed by a game with one thread; a larger nursery makes collections rare
RTS=(-rtsopts=ignoreAll "-with-rtsopts=-V0 -A16m")
mkdir -p "$OUT" "$DIST"

test_step() {
  "$GHC_MAC_ARM" "${FLAGS[@]}" -O1 -v1 -outputdir "$OUT/o-test" --make test/Spec.hs -o "$OUT/spec"
  "$OUT/spec"
}
mac_arch() { # compiler arch
  local ghc=$1 arch=$2 path=$PATH
  # on Macs whose developer tools are ARM only, the Intel compiler calls them through these wrappers
  [ "$arch" = x86_64 ] && [ -d "$TOOLS/x86tools" ] && path=$TOOLS/x86tools:$path
  PATH=$path MACOSX_DEPLOYMENT_TARGET=13.0 "$ghc" "${FLAGS[@]}" "${RTS[@]}" -v1 -outputdir "$OUT/o-mac-$arch" --make app/Main.hs -o "$OUT/iron-$arch" \
    -framework Cocoa -framework QuartzCore -framework AudioToolbox -optl-Wl,-dead_strip,-x
}
mac() {
  mac_arch "$GHC_MAC_ARM" arm64 & local a=$!
  mac_arch "$GHC_MAC_INTEL" x86_64 & local b=$!
  wait $a; wait $b
  local app="$OUT/Iron Meridian.app"
  mkdir -p "$app/Contents/MacOS" "$app/Contents/Resources" "$OUT/icon.iconset"
  lipo -create "$OUT/iron-arm64" "$OUT/iron-x86_64" -output "$app/Contents/MacOS/IronMeridian"
  for s in 16 32 128 256 512; do
    sips -z $s $s assets/icon.png --out "$OUT/icon.iconset/icon_${s}x$s.png" >/dev/null
    sips -z $((s * 2)) $((s * 2)) assets/icon.png --out "$OUT/icon.iconset/icon_${s}x$s@2x.png" >/dev/null
  done
  iconutil -c icns "$OUT/icon.iconset" -o "$app/Contents/Resources/icon.icns"
  local min; min=$(for a in arm64 x86_64; do otool -arch $a -l "$app/Contents/MacOS/IronMeridian" | awk '/minos|LC_VERSION_MIN_MACOSX/{f=1} $1=="minos"||($1=="version"&&f){print $2;exit}'; done | sort -V | tail -1)
  cat >"$app/Contents/Info.plist" <<P
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
<key>CFBundleName</key><string>Iron Meridian</string>
<key>CFBundleIdentifier</key><string>game.ironmeridian.haskell</string>
<key>CFBundleExecutable</key><string>IronMeridian</string>
<key>CFBundleIconFile</key><string>icon</string>
<key>CFBundlePackageType</key><string>APPL</string>
<key>CFBundleShortVersionString</key><string>$VER</string>
<key>CFBundleVersion</key><string>$VER</string>
<key>LSMinimumSystemVersion</key><string>$min</string>
<key>LSApplicationCategoryType</key><string>public.app-category.strategy-games</string>
<key>NSHighResolutionCapable</key><true/>
</dict></plist>
P
  codesign --force --sign - "$app"
  ditto -c -k --norsrc --noextattr --keepParent "$app" "$DIST/IronMeridian-Haskell-$VER-macos-universal.zip"
  echo "built $DIST/IronMeridian-Haskell-$VER-macos-universal.zip (macOS $min or later)"
}
linux_native() {
  "${GHC:-ghc}" "${FLAGS[@]}" "${RTS[@]}" -v1 -outputdir "$OUT/o-linux" -split-sections --make app/Main.hs -o "$OUT/iron-meridian" -optl-s -optl-Wl,--gc-sections
}
windows_native() { # RUN_WIN=wine runs the compiler under Wine; WIN_RES is the compiled icon from the windows-icon step
  local ghc=${GHC_WIN:-ghc} run=${RUN_WIN:-}
  $run "$ghc" "${FLAGS[@]}" "${RTS[@]}" -v1 -split-sections -outputdir o-windows --make app/Main.hs -o IronMeridian.exe ${WIN_RES:-} \
    -luser32 -lgdi32 -lwinmm -optl-mwindows -optl-s
}
windows_icon() { # needs windres from mingw-w64
  printf '1 ICON "assets/icon.ico"\n1 VERSIONINFO\nFILEVERSION 1,0,0,0\nBEGIN\nBLOCK "StringFileInfo"\nBEGIN\nBLOCK "040904b0"\nBEGIN\nVALUE "ProductName","Iron Meridian"\nVALUE "FileDescription","Iron Meridian"\nVALUE "ProductVersion","%s"\nEND\nEND\nEND\n' $VER >"$OUT/app.rc"
  x86_64-w64-mingw32-windres "$OUT/app.rc" -O coff -o "$OUT/app-res.o"
}
pack_linux() { # arch program
  local d="$OUT/IronMeridian-Haskell-$VER-linux-$1"; mkdir -p "$d"
  cp "$2" "$d/iron-meridian"; chmod 755 "$d/iron-meridian"; cp README.md assets/icon.png "$d/"
  printf '[Desktop Entry]\nType=Application\nName=Iron Meridian\nExec=iron-meridian\nIcon=iron-meridian\nCategories=Game;StrategyGame;\n' >"$d/iron-meridian.desktop"
  COPYFILE_DISABLE=1 tar --no-xattrs -C "$OUT" -czf "$DIST/$(basename "$d").tar.gz" "$(basename "$d")"
  echo "built $DIST/$(basename "$d").tar.gz"
}
pack_windows() { # program
  local d="$OUT/IronMeridian-Haskell-windows"; mkdir -p "$d"
  cp "$1" "$d/IronMeridian.exe"; cp README.md "$d/README.txt"
  ditto -c -k --norsrc --noextattr --keepParent "$d" "$DIST/IronMeridian-Haskell-$VER-windows-x64.zip"
  echo "built $DIST/IronMeridian-Haskell-$VER-windows-x64.zip"
}
[ $# -gt 0 ] || { sed -n '2,12p' "$0" | cut -c3-; exit 1; }
while [ $# -gt 0 ]; do
  case $1 in
    test) test_step; shift ;;
    mac) mac; shift ;;
    linux-native) linux_native; shift ;;
    windows-icon) windows_icon; shift ;;
    windows-native) windows_native; shift ;;
    pack-linux) pack_linux "$2" "$3"; shift 3 ;;
    pack-windows) pack_windows "$2"; shift 2 ;;
    *) echo "unknown step: $1"; exit 1 ;;
  esac
done
