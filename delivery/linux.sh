#!/bin/sh
# Builds the packages for Linux, a tar.gz and an AppImage, in delivery/out/. Needs Docker, and
# SBCL with Quicklisp. The first time takes some minutes, as it builds SBCL and raylib.
set -eu
. "$(dirname "$0")/common.sh"
work=$out/linux

echo "Preparing the container ..."
docker build -q -t the-world-linux "$here/linux"
prepare "$work"
cp "$here/linux/package.sh" "$here/linux/appimage-runtime.txt" "$work/"
echo "Building ..."
docker run --rm -u "$(id -u):$(id -g)" -v "$work:/work" the-world-linux \
    sh /work/package.sh "$version"
mv "$work"/the-world-*.tar.gz "$work"/the-world-*.AppImage "$out/"
ls -l "$out"/the-world-*-linux-*
