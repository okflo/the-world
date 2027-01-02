# Used by linux.sh and windows.sh: prepares the directory "work" with everything to build.
# Sets: here (this directory), out, version.
here=$(cd "$(dirname "$0")" && pwd)
out=$here/out
version=$(sed -n 's/^ *:version "\(.*\)".*/\1/p' "$here/../the-world.asd" | head -1)

prepare() { # directory
    # it only contains, what these scripts have made
    rm -rf "$1"
    mkdir -p "$1/assets"
    echo "Collecting the sources ..."
    SOURCES=$1/sources LICENSES=$1/licenses \
        sbcl --non-interactive --load "$here/sources.lisp" > "$1/sources.log" 2>&1 \
        || { tail -40 "$1/sources.log"; exit 1; }
    # the game itself only needs the images and sounds
    cp "$here"/../assets/*.png "$here"/../assets/*.wav "$1/assets/"
    rm -f "$1/assets/tilset-mono.png"
    cp "$here/build.lisp" "$here/README.txt" "$here/icon.png" "$1/"
    cp "$here/../LICENSE" "$1/LICENSE.txt"
    cp "$here/raylib-parts-license.txt" "$1/licenses/raylib-parts.txt"
}
