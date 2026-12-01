#!/bin/sh
# test/zip.sh -- cram's zip writer, checked by readers that are not cram.
#
#   test/zip.sh WORKDIR [LISP ...]        e.g. test/zip.sh /tmp/zt "$LISP" modus
#
# For each LISP (default: $LISP, else sbcl), `LISP --script test/zip.lisp WORKDIR/LISP` writes a zip,
# and then: Info-ZIP's `unzip -t` tests it (UNZIP_BIN=... to name the binary), Python's zipfile
# tests it (testzip), 7-Zip's `7zz t` too where it is installed, every file extracted by unzip is compared byte for byte with what was
# put in, and every entry's Unix mode (as unzip restores it, and as the external attributes
# say) is the one given.  With two or more Lisps, their zips must be the same bytes (cmp).
# Last line "ZIP PASS" or "ZIP FAIL".
set -u
HERE=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
W=${1:?usage: test/zip.sh WORKDIR [LISP ...]}; shift
[ $# -gt 0 ] || set -- "${LISP:-sbcl}"
UNZIP_BIN=${UNZIP_BIN:-unzip}
fail=0
first=
for L in "$@"; do
  d="$W/$(basename "$L")"
  rm -rf "$d"; mkdir -p "$d"
  if ! "$L" --script "$HERE/zip.lisp" "$d" > "$d/log" 2>&1 || ! grep -q "ZIP WROTE" "$d/log"; then
    echo "FAIL: $L did not write the zip:"; tail -5 "$d/log"; fail=1; continue
  fi
  z="$d/test.zip"
  echo "$L: $(wc -c < "$z") bytes, sha256 $(sha256sum "$z" | cut -c1-16)"
  if "$UNZIP_BIN" -tq "$z" > "$d/unzip-t" 2>&1; then echo "  unzip -t: $(cat "$d/unzip-t")"
  else echo "FAIL: unzip -t:"; cat "$d/unzip-t"; fail=1; fi
  if command -v 7zz > /dev/null; then
    if 7zz t "$z" > "$d/7z-t" 2>&1; then echo "  7zz t: $(grep -c . "$d/7z-t") lines, Everything is Ok"
    else echo "FAIL: 7zz t:"; tail -5 "$d/7z-t"; fail=1; fi
  fi
  mkdir -p "$d/x" && (cd "$d/x" && "$UNZIP_BIN" -q "$z") || { echo "FAIL: unzip"; fail=1; }
  python3 -I - "$z" "$d" <<'PY' || fail=1
import sys, os, stat, zipfile
z, d = sys.argv[1], sys.argv[2]
bad = 0
with zipfile.ZipFile(z) as zf:
    r = zf.testzip()
    if r is not None: print("FAIL: zipfile.testzip:", r); bad = 1
    infos = {i.filename: i for i in zf.infolist()}
    methods = {}
    for i in zf.infolist(): methods[i.compress_type] = methods.get(i.compress_type, 0) + 1
    print("  zipfile: %d entries, methods %s" % (len(infos), methods))
    want = [l.split() for l in open(os.path.join(d, "expect.txt"))]
    if [n for n, _ in want] != [i.filename for i in zf.infolist()]:
        print("FAIL: entry order", [i.filename for i in zf.infolist()]); bad = 1
    for name, mode in want:
        mode = int(mode, 8); i = infos[name]
        if i.create_system != 3: print("FAIL: %s made by %d" % (name, i.create_system)); bad = 1
        if i.date_time != (1980, 1, 1, 0, 0, 0): print("FAIL: %s date %s" % (name, i.date_time)); bad = 1
        if i.extra: print("FAIL: %s has an extra field" % name); bad = 1
        attr = i.external_attr >> 16
        isdir = name.endswith("/")
        if stat.S_IMODE(attr) != mode or (stat.S_ISDIR(attr) if isdir else stat.S_ISREG(attr)) is False:
            print("FAIL: %s attributes %o, want %o" % (name, attr, mode)); bad = 1
        x = os.path.join(d, "x", name)
        if isdir:
            if not os.path.isdir(x): print("FAIL: %s not extracted" % name); bad = 1
        else:
            got = open(x, "rb").read()
            if got != open(os.path.join(d, "expect", name), "rb").read() or got != zf.read(name):
                print("FAIL: %s differs" % name); bad = 1
        m = stat.S_IMODE(os.stat(x).st_mode)
        if m != mode: print("FAIL: %s unzipped as %o, want %o" % (name, m, mode)); bad = 1
    print("  %d entries compared, modes as given" % len(want) if not bad else "  MISMATCHES")
sys.exit(bad)
PY
  if [ -z "$first" ]; then first=$z
  elif cmp "$first" "$z"; then echo "  cmp: the same bytes as $(basename "$(dirname "$first")")'s"
  else echo "FAIL: $L's zip differs from $(basename "$(dirname "$first")")'s"; fail=1; fi
done
[ $fail = 0 ] && echo "ZIP PASS" || echo "ZIP FAIL"
exit $fail
