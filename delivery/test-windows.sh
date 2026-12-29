#!/bin/sh
# Unpacks the zip for Windows into a directory with an umlaut, as there may be one in the name
# of a user, and lets the game test itself in a Wine without any tools for developers. This
# Wine is in delivery/out/test-windows/ and is used again the next time. The screenshot is in
# delivery/out/test/. Needs Wine, 7z and xvfb-run, and windows.sh has to run before.
# It doesn't replace a test on a real Windows.
set -eu
. "$(dirname "$0")/common.sh"
name=the-world-$version-windows-x86_64
place=$out/test-windows/Jörg
mkdir -p "$place" "$out/test"
7z x -y -bso0 -o"$place" "$out/$name.zip"

export WINEPREFIX=$out/test-windows/wine WINEDEBUG=-all
export WINEDLLOVERRIDES="mscoree,mshtml,winemenubuilder.exe="
log=$out/test/windows.log
# not from the directory of the game, it has to find its images by itself
cd /
if xvfb-run -a sh -c 'wineboot -i; timeout 60 wine "$1" --self-test windows.png' sh \
    "$place/$name/the-world.exe" > "$log" 2>&1
then cp "$place/$name/windows.png" "$out/test/"
     echo "fine    Windows (Wine)"
else echo "FAILED  Windows (Wine), see $log"; tail -5 "$log"; exit 1
fi
