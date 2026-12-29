#!/bin/sh
# Builds the package for Windows, a zip, in delivery/out/, with SBCL for Windows in Wine. Needs
# Wine, 7z, curl, and SBCL with Quicklisp. Everything else is downloaded once.
set -eu
. "$(dirname "$0")/common.sh"
work=$out/windows
tools=$out/windows-tools
name=the-world-$version-windows-x86_64

fetch() { # file, checksum, address
    [ -f "$tools/$1" ] || curl -fL --progress-bar -o "$tools/$1.part" "$3"
    [ -f "$tools/$1" ] || mv "$tools/$1.part" "$tools/$1"
    echo "$2  $tools/$1" | sha256sum -c --quiet
}

# its own Wine, the one of the user stays as it is
export WINEPREFIX=$tools/wine WINEDEBUG=-all
export WINEDLLOVERRIDES="mscoree,mshtml,winemenubuilder.exe="

windows_path() { # file or directory
    printf 'Z:%s' "$1" | tr / '\\\\'
}

echo "Preparing the tools ..."
mkdir -p "$tools"
fetch sbcl.msi 061fc142bc8babb6c2b3e04982f803aa8a6f33a69216132b986c058745a9a5cd \
    https://downloads.sourceforge.net/project/sbcl/sbcl/2.7.0/sbcl-2.7.0-x86-64-windows-binary.msi
fetch raylib.zip 48ba378d100fe7e13fc2c35d708764b855b815596f3b0a31746e37259283961f \
    https://github.com/raysan5/raylib/releases/download/6.2/raylib-6.2_win64_mingw-w64.zip
fetch gcc.exe 4b83a2d99084cd47a63d7845cfcf6cb21423a2b941ef59f7b17d152d82e3333a \
    https://github.com/skeeto/w64devkit/releases/download/v2.12.1/w64devkit-x64-2.12.1.7z.exe
fetch libffi.tar.zst 760633a988e63c378ca854e3d3fa474d4506efd6fca3c5f820128d8d83d965bf \
    https://repo.msys2.org/mingw/mingw64/mingw-w64-x86_64-libffi-3.8.3-1-any.pkg.tar.zst

if [ ! -f "$tools/ready" ]; then
    rm -rf "$tools/unpacked"
    mkdir -p "$tools/unpacked/gcc" "$tools/unpacked/raylib" "$tools/unpacked/libffi"
    7z x -y -bso0 -o"$tools/unpacked/gcc" "$tools/gcc.exe"
    7z x -y -bso0 -o"$tools/unpacked/raylib" "$tools/raylib.zip"
    tar xf "$tools/libffi.tar.zst" -C "$tools/unpacked/libffi"
    wineboot -i > /dev/null 2>&1
    wine msiexec /a "$(windows_path "$tools/sbcl.msi")" /qn \
        TARGETDIR="$(windows_path "$tools/unpacked/sbcl")"
    # the runtime of SBCL becomes the program, so it gets the icon
    lisp="$tools/unpacked/sbcl/PFiles/Steel Bank Common Lisp"
    bin=$tools/unpacked/gcc/w64devkit/bin
    cd "$tools/unpacked"
    wine "$bin/gcc.exe" -O2 -o icon.exe "$(windows_path "$here/windows/icon.c")"
    wine "$bin/strip.exe" "$(windows_path "$lisp/sbcl.exe")"
    wine icon.exe "$(windows_path "$lisp/sbcl.exe")" "$(windows_path "$here/icon.ico")"
    touch "$tools/ready"
fi

# draws, if there is no driver for the graphics card
mesa=$tools/mesa-26.3.3
fetch mesa.7z fd4038ac84d1e95b72675178c9fe02b92ae5eb8b8683d3bfe64c21704944e97e \
    https://github.com/pal1000/mesa-dist-win/releases/download/26.3.3/mesa3d-26.3.3-release-mingw.7z
7z x -y -bso0 -o"$mesa" "$tools/mesa.7z" x64/opengl32.dll x64/libgallium_wgl.dll

prepare "$work"
echo "Building ..."
unpacked=$tools/unpacked
raylib=$(echo "$unpacked"/raylib/*/)
mkdir -p "$work/$name"
cp "$raylib/lib/raylib.dll" "$unpacked/libffi/mingw64/bin/libffi-8.dll" "$work/$name/"
cd "$work/$name"
WINEPATH="$(windows_path "$unpacked/gcc/w64devkit/bin");$(windows_path "$work/$name")" \
SBCL_HOME="$(windows_path "$unpacked/sbcl/PFiles/Steel Bank Common Lisp")" \
C_INCLUDE_PATH="$(windows_path "$unpacked/libffi/mingw64/include")" CC=gcc \
SOURCES="Z:$work/sources" PROGRAM="Z:$work/$name/the-world.exe" \
    wine "$unpacked/sbcl/PFiles/Steel Bank Common Lisp/sbcl.exe" \
    --non-interactive --no-sysinit --no-userinit --load "Z:$work/build.lisp" \
    > "$work/build.log" 2>&1 \
    || { tail -40 "$work/build.log"; exit 1; }

cp -r "$work/assets" "$work/licenses" "$work/README.txt" "$work/LICENSE.txt" .
mkdir software
cp "$mesa/x64/opengl32.dll" "$mesa/x64/libgallium_wgl.dll" software/
cp "$here/windows/mesa-license.txt" licenses/mesa.txt
cp "$raylib/LICENSE" licenses/raylib.txt
cp "$unpacked"/libffi/mingw64/share/licenses/libffi/LICENSE licenses/libffi.txt
cp "$here/windows/sbcl-license.txt" licenses/sbcl.txt
# SBCL, raylib and libffi were built with this compiler, parts of it are in them
cp "$unpacked/gcc/w64devkit/COPYING.MinGW-w64-runtime.txt" licenses/mingw-w64.txt
cd ..
rm -f "$out/$name.zip"
7z a -tzip -bso0 "$out/$name.zip" "$name"
ls -l "$out/$name.zip"
