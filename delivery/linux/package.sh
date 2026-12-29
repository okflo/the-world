#!/bin/sh
# Runs in the container, see ../linux.sh. Builds the program and makes both packages.
# /work contains sources/, licenses/ and assets/, the packages are written to it.
set -eu
version=$1
name=the-world-$version-linux-x86_64
export HOME=/tmp
cd /work

mkdir -p "$name/lib"
LD_LIBRARY_PATH=/delivery/lib SOURCES=/work/sources PROGRAM="/work/$name/the-world" \
    /usr/local/bin/sbcl --non-interactive --no-sysinit --no-userinit \
    --load /work/build.lisp > build.log 2>&1 \
    || { tail -40 build.log; exit 1; }
cp /delivery/lib/* "$name/lib/"
cp -r assets licenses "$name/"
cp /delivery/licenses/* "$name/licenses/"
cp README.txt LICENSE.txt icon.png "$name/"

tar czf "$name.tar.gz" "$name"

# The same directory with what an AppImage needs in addition
cp -r "$name" AppDir
ln -s the-world AppDir/AppRun
mv AppDir/icon.png AppDir/the-world.png
cp appimage-runtime.txt AppDir/licenses/
cat > AppDir/the-world.desktop <<END
[Desktop Entry]
Type=Application
Name=The World
Comment=A strategy game
Exec=the-world
Icon=the-world
Categories=Game;StrategyGame;
END
mksquashfs AppDir AppDir.squashfs -root-owned -noappend -quiet -no-progress
cat /delivery/runtime AppDir.squashfs > "$name.AppImage"
chmod +x "$name.AppImage"
