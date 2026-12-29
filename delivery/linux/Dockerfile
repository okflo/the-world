# Everything to build the game for Linux. Debian is an old one on purpose: programs only run
# with the same or a newer glibc than the one, they were built with (here 2.31).
# It isn't maintained any more, so its packages come from the snapshot of the same day as the
# image, that is named in its sources.list.
FROM debian:11@sha256:6f519a81440354a85eb592c5f32109ab80605f6b892455983a6f618bf87fabe9

RUN sed -i -e '/^deb /d' -e 's/^# deb /deb [check-valid-until=no] /' /etc/apt/sources.list \
    && apt-get update && apt-get install -o Acquire::Retries=5 -y --no-install-recommends \
    ca-certificates curl bzip2 gcc make libc6-dev pkg-config sbcl squashfs-tools \
    libffi-dev libgl1-mesa-dev libx11-dev libxrandr-dev libxinerama-dev \
    libxcursor-dev libxi-dev \
    && rm -rf /var/lib/apt/lists/*

# raylib, the same version as cl-raylib is used with
RUN curl -fsSL -o /tmp/raylib.tar.gz \
        https://github.com/raysan5/raylib/archive/refs/tags/6.2.tar.gz \
    && echo "df7a13129b1bec9e73a6962efff170beba310ee6eab8f94cd000b7316b4db5ee  /tmp/raylib.tar.gz" \
        | sha256sum -c \
    && tar xf /tmp/raylib.tar.gz -C /tmp \
    && make -C /tmp/raylib-6.2/src -j8 PLATFORM=PLATFORM_DESKTOP RAYLIB_LIBTYPE=SHARED \
    && mkdir -p /delivery/lib /delivery/licenses \
    && cp -L /tmp/raylib-6.2/src/libraylib.so /delivery/lib/ \
    && strip --strip-unneeded /delivery/lib/libraylib.so \
    && cp /tmp/raylib-6.2/LICENSE /delivery/licenses/raylib.txt \
    && rm -rf /tmp/raylib*

# SBCL, built by the old one of Debian. Without compression it doesn't need zstd.
RUN curl -fsSL -o /tmp/sbcl.tar.bz2 \
        https://downloads.sourceforge.net/project/sbcl/sbcl/2.7.0/sbcl-2.7.0-source.tar.bz2 \
    && echo "e53a19dae911fd4071368b68701766cda4891c013fcbc1cc6ae0e72bc75a0d88  /tmp/sbcl.tar.bz2" \
        | sha256sum -c \
    && tar xf /tmp/sbcl.tar.bz2 -C /tmp \
    && cd /tmp/sbcl-2.7.0 && sh make.sh --prefix=/usr/local && sh install.sh \
    && cp COPYING /delivery/licenses/sbcl.txt \
    && rm -rf /tmp/sbcl*

RUN cp -L /usr/lib/x86_64-linux-gnu/libffi.so /delivery/lib/libffi.so \
    && cp /usr/share/doc/libffi-dev/copyright /delivery/licenses/libffi.txt

# What starts an AppImage
RUN curl -fsSL -o /delivery/runtime \
        https://github.com/AppImage/type2-runtime/releases/download/20251108/runtime-x86_64 \
    && echo "2fca8b443c92510f1483a883f60061ad09b46b978b2631c807cd873a47ec260d  /delivery/runtime" \
        | sha256sum -c
