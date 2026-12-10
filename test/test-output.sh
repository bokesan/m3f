#!/bin/sh

for raw in test/resources/raw?.3FR ; do
    for flags in "" "-U" "-UV" "--privacy" ; do
	name=`basename "$raw" .3FR`
	if ./m3f $flags $raw | diff -tdu - "test/resources/$name$flags.txt" ; then
	    echo "m3f $flags ${raw}: success"
	else
	    echo "m3f $flags ${raw}: failed"
	    exit 1
	fi
    done
done

# A broken file must be reported, must not stop processing of the
# remaining files, and must make the exit status non-zero.
bad=bad$$.3FR
head -c 6 test/resources/raw1.3FR > $bad
out=`./m3f $bad test/resources/raw1.3FR 2>/dev/null`
status=$?
err=`./m3f $bad 2>&1 >/dev/null`
rm -f $bad
if [ $status -ne 1 ]; then
    echo "broken file: expected exit status 1, got $status"
    exit 1
fi
if ! echo "$out" | grep -q "Serial Number: JT63001117"; then
    echo "broken file: following file was not processed"
    exit 1
fi
if [ "$err" != "m3f: $bad: unexpected end of file (truncated or malformed file?)" ]; then
    echo "broken file: unexpected error message: $err"
    exit 1
fi
echo "broken file handling: success"
