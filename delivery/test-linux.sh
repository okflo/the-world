#!/bin/sh
# Starts both packages for Linux in containers with other distributions and lets the game test
# itself there, see SELF-TEST in main.lisp. The graphics are only simulated (Mesa, Xvfb).
# A screenshot for each is in delivery/out/test/. Needs Docker, and linux.sh has to run before.
set -eu
. "$(dirname "$0")/common.sh"
name=the-world-$version-linux-x86_64
mkdir -p "$out/test"

debian="apt-get update -qq && DEBIAN_FRONTEND=noninteractive apt-get install -y -qq --no-install-recommends xvfb xauth libgl1 libgl1-mesa-dri libglx-mesa0 libxrandr2 libxinerama1 libxcursor1 libxi6"
fedora="dnf install -y -q xorg-x11-server-Xvfb xauth mesa-libGL mesa-dri-drivers libXrandr libXinerama libXcursor libXi tar gzip"

test_in() { # image, installing
    picture=$(echo "$1" | tr ':/' '--').png
    log=$out/test/$(echo "$1" | tr ":/" "--").log
    if docker run --rm -v "$out:/out:ro" -v "$out/test:/result" "$1" sh -c "
        ( $2 ) > /tmp/install.log 2>&1 || { tail -5 /tmp/install.log; exit 1; }
        echo glibc \$(ldd --version 2>&1 | head -1 | grep -o '[0-9.]*$')
        mkdir -p /tmp/a && cd /tmp/a && tar xzf /out/$name.tar.gz
        cp /out/$name.AppImage /tmp/ && cd /tmp
        (Xvfb :9 -screen 0 1280x1024x24 > /dev/null 2>&1 &) ; sleep 2; export DISPLAY=:9
        echo 'tar.gz:'   && /tmp/a/$name/the-world --self-test tar.png \
        && echo 'AppImage:' && ./$name.AppImage --appimage-extract-and-run --self-test $picture \
        && cp $picture /result/ && chown $(id -u):$(id -g) /result/$picture" > "$log" 2>&1
    then echo "fine    $1  ($(grep "^glibc" "$log"))"
    else echo "FAILED  $1, see $log"; tail -5 "$log"; return 1
    fi
}

failed=0
# at the same time, each of them mostly waits for its downloads
test_in debian:12 "$debian" & jobs="$!"
test_in debian:13 "$debian" & jobs="$jobs $!"
test_in ubuntu:20.04 "$debian" & jobs="$jobs $!"
test_in ubuntu:24.04 "$debian" & jobs="$jobs $!"
test_in fedora:latest "$fedora" & jobs="$jobs $!"
for job in $jobs; do wait "$job" || failed=1; done
exit $failed
