#!/bin/sh
# Unpacks the zip for Windows into a directory with an umlaut and a space, as there may be some
# in the name of a user, and lets the game test itself in a Wine without any tools for
# developers. This Wine is in delivery/out/test-windows/ and is used again the next time. The
# screenshots are in delivery/out/test/. Needs Wine, 7z and xvfb-run, and windows.sh has to run before.
# The second test has no OpenGL from the system, so the game has to use its own.
# It doesn't replace a test on a real Windows.
set -eu
. "$(dirname "$0")/common.sh"
name=the-world-$version-windows-x86_64
place=$out/test-windows/"Jörg Test"
mkdir -p "$place" "$out/test"
7z x -y -bso0 -o"$place" "$out/$name.zip"

export WINEPREFIX=$out/test-windows/wine WINEDEBUG=-all
overrides="mscoree,mshtml,winemenubuilder.exe="
# not from the directory of the game, it has to find its images by itself
cd /
result=0
try() { # name, title, overrides, expected text
    log=$out/test/$1.log
    if WINEDLLOVERRIDES=$3 xvfb-run -a sh -c \
           'wineboot -i; timeout 100 wine "$1" --self-test "$2"' sh \
           "$place/$name/the-world.exe" "$1.png" > "$log" 2>&1 && grep -q "$4" "$log"
    then cp "$place/$name/$1.png" "$out/test/"
         echo "fine    $2"
    else echo "FAILED  $2, see $log"; tail -5 "$log"; result=1
    fi
}
try windows "Windows (Wine)" "$overrides" "works\."
try windows-software "Windows (Wine) without OpenGL" "$overrides;opengl32=n" "drawn by software"
exit $result
