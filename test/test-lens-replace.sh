#!/bin/sh

# Lens fields are written as a unit; replacing a lens requires --force.

file=lens$$.3FR
conf=lens$$.conf
xz -dc test/resources/dark_907x.3FR.xz > $file

cat > $conf <<CONF
[lens]
name = Alpha 2.8/100
tag = a
make = Alpha Optics
serial number = A123
focal length = 100
max aperture = 2.8

[lens]
name = Beta 2.4/80
tag = b
focal length = 80
max aperture = 2.4

[lens]
name = Gamma
tag = c
CONF

cleanup() {
    rm -f $file $file.bak $file.before $conf
}

error() {
    echo "error: $1"
    cleanup
    exit 1
}

m3f() {
    rm -f $file.bak
    ./m3f --config=$conf "$@" $file
}

expect() {
    out=`exiftool -S -n -LensModel -LensMake -LensSerialNumber -FocalLength -FNumber $file | tr '\n' ';'`
    if [ "$out" != "$1" ]; then
	error "$2: expected '$1', got '$out'"
    fi
}

m3f --lens=a || error "setting lens a failed"
expect "LensModel: Alpha 2.8/100;LensMake: Alpha Optics;LensSerialNumber: A123;FocalLength: 100;" "set lens a"

cp $file $file.before
if m3f --lens=b 2>/dev/null; then
    error "replacing lens without --force succeeded"
fi
cmp -s $file $file.before || error "file modified when replacing lens without --force"

m3f --lens=a --fnumber=8 || error "re-applying the same lens failed"
expect "LensModel: Alpha 2.8/100;LensMake: Alpha Optics;LensSerialNumber: A123;FocalLength: 100;FNumber: 8;" "same lens"

m3f --lens=b --force || error "replacing lens with --force failed"
expect "LensModel: Beta 2.4/80;FocalLength: 80;FNumber: 8;" "replace a by b"

m3f --lens=c --force || error "replacing lens with --force failed"
expect "LensModel: Gamma;FNumber: 8;" "replace b by c (unknown focal length)"

cleanup
echo "lens replacement: success"
