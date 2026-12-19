#!/bin/sh
# Build the upstream release-20211125 writer, pinned by commit and SHA-256.
set -eu
prefix=${1:?usage: install_native_lha.sh ABSOLUTE_PREFIX}
case "$prefix" in /*) ;; *) echo 'prefix must be absolute' >&2; exit 1 ;; esac
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT HUP INT TERM
commit=72b97b87a131e88cc95b9068d521f3ecb56af9db
curl -fLsS "https://codeload.github.com/jca02266/lha/tar.gz/$commit" -o "$work/source.tar.gz"
python3 - "$work/source.tar.gz" <<'PY'
import hashlib, pathlib, sys
if hashlib.sha256(pathlib.Path(sys.argv[1]).read_bytes()).hexdigest() != 'c164577ad479d806765c44f2a8037e78d2d6776079dd8a0b24beb0612925893a':
    sys.exit('native lha source checksum mismatch')
PY
tar -xzf "$work/source.tar.gz" -C "$work"
cd "$work/lha-$commit"
autoreconf -is
./configure --disable-multibyte-filename --prefix="$prefix" CFLAGS=-std=gnu89
make
make install
"$prefix/bin/lha" --version
