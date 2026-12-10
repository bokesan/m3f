#!/bin/sh

# Files taken with a native lens must never be modified, not even with --force.

file=native$$.3FR
cp test/resources/raw1.3FR $file

error() {
    echo "error: $1"
    rm -f $file $file.bak
    exit 1
}

for flags in "--fnumber=8" "--focallength=50 --force" ; do
    if err=`./m3f $flags $file 2>&1` ; then
	error "m3f $flags succeeded on a native lens file"
    fi
    case "$err" in
	*"native lens (XCD 28P)"*) ;;
	*) error "unexpected message for m3f $flags: $err" ;;
    esac
    if ! cmp -s $file test/resources/raw1.3FR ; then
	error "native lens file was modified by m3f $flags"
    fi
    if [ -e $file.bak ]; then
	error "backup file created by m3f $flags"
    fi
done

rm -f $file
echo "native lens file not modified: success"
