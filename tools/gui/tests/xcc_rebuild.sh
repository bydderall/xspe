# SPDX-License-Identifier: GPL-3.0-or-later
# Test automatic rebuild of xcc from a synced source tree when tools/xcc is newer than the bundled xcc,
# reuse of the shared .xcc-host build across consoles, synced tools/xcc/libc selection, and cmk.c's
# __gui_cc_runkit / --cbcaot forwarding. Usage: sh tests/xcc_rebuild.sh ./xmbtools
set -eu
builder=$1
tmp=$(mktemp -d "${TMPDIR:-/tmp}/gui-check-xcc.XXXXXX")
trap 'rm -rf "$tmp"' EXIT

mkdir -p "$tmp/dist" "$tmp/old-libc" "$tmp/src/src/sys/t1" "$tmp/src/tools/xcc/src" "$tmp/src/tools/xcc/libc" "$tmp/build"
: > "$tmp/src/tools/xcc/libc/README.md"
: > "$tmp/src/tools/xcc/src/main.lisp"

cat > "$tmp/dist/cbcaot" <<'EOF'
#!/bin/sh
exit 0
EOF
chmod +x "$tmp/dist/cbcaot"

# Bundled fake xcc: succeeds on small files (building rebuilt_xcc), fails on kit.c (old cap bug).
cat > "$tmp/dist/xcc" <<'EOF'
#!/bin/sh
for a in "$@"; do
	if [ "$a" = "--version" ]; then
		echo "xcc (xspe) 0.1-bundled"
		exit 0
	fi
done
set -- "$@"
args=""
skip=0
for a in "$@"; do
	if [ "$skip" = 1 ]; then
		skip=0
		continue
	fi
	case "$a" in
	--libc-dir|--cbcaot|--cbcaot-a64) skip=1 ;;
	-static|--aot-shared) ;;
	--syslib) echo "$a" >> "$(dirname "$0")/../bundled_args.log" ;;
	*kit.c)
		echo "xcc: a capacity is full (7, xcc-out (16777216))" >&2
		exit 1
		;;
	*) args="$args $(printf '%s' "$a" | sed "s/'/'\\\\''/g; s/^/'/; s/\$/'/")" ;;
	esac
done
eval "exec cc $args"
EOF
chmod +x "$tmp/dist/xcc"

# Rebuilt xcc (compiled from C by the bundled xcc): prints 9.9-rebuilt, logs xcc flags, compiles kit.c.
cat > "$tmp/src/tools/xcc/rebuilt_xcc.c" <<EOF
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

int main(int argc, char **argv)
{
	for (int i = 1; i < argc; i++) {
		if (!strcmp(argv[i], "--version")) {
			puts("xcc (xspe) 9.9-rebuilt");
			return 0;
		}
	}
	FILE *log = fopen("$tmp/rebuilt_args.log", "a");
	char **out = calloc((size_t)argc + 2, sizeof *out);
	int n = 0;
	out[n++] = "cc";
	for (int i = 1; i < argc; i++) {
		if (!strcmp(argv[i], "--libc-dir") || !strcmp(argv[i], "--cbcaot") || !strcmp(argv[i], "--cbcaot-a64")) {
			if (log && i + 1 < argc)
				fprintf(log, "%s %s\n", argv[i], argv[i + 1]);
			i++;
			continue;
		}
		if (log && !strcmp(argv[i], "--syslib"))
			fprintf(log, "%s\\n", argv[i]);
		if (!strcmp(argv[i], "-static") || !strcmp(argv[i], "--aot-shared") || !strcmp(argv[i], "--syslib"))
			continue;
		out[n++] = argv[i];
	}
	if (log)
		fclose(log);
	out[n] = NULL;
	execvp("cc", out);
	return 127;
}
EOF

cat > "$tmp/src/tools/xcc/CMakeLists.txt" <<'EOF'
add_executable(xcc rebuilt_xcc.c)
EOF

cat > "$tmp/src/kit.c" <<'EOF'
#include <stdio.h>
int main(void) { puts("kit built ok"); return 0; }
EOF

cat > "$tmp/src/CMakeLists.txt" <<'EOF'
cmake_minimum_required(VERSION 3.28)
project(xspe C)
option(XSPE_BUILD_XCC "build tools/xcc" OFF)
set(XSPE_PREFIX kit)
if(XSPE_BUILD_XCC)
    if(NOT XSPE_MACHINE STREQUAL "cbc")
        message(FATAL_ERROR "expected XSPE_MACHINE=cbc for xcc rebuild, got ${XSPE_MACHINE}")
    endif()
    if(NOT XSPE_MODE STREQUAL "lle")
        message(FATAL_ERROR "expected XSPE_MODE=lle for cbc xcc rebuild, got ${XSPE_MODE}")
    endif()
    if(NOT XSPE_GPU STREQUAL "sw" OR NOT XSPE_GPUS STREQUAL "sw")
        message(FATAL_ERROR "expected XSPE_GPU=sw and XSPE_GPUS=sw for xcc rebuild, got ${XSPE_GPU} / ${XSPE_GPUS}")
    endif()
    add_subdirectory(tools/xcc)
else()
    add_executable(kit kit.c)
endif()
EOF

# Make bundled xcc older than tools/xcc sources
touch -t 202001010000 "$tmp/dist/xcc"

# 1. Build t1.hle: must rebuild xcc into .xcc-host, switch to rebuilt xcc + synced libc + cbcaot, and build kit.
if ! "$builder" --src "$tmp/src" --build t1 hle --out "$tmp/build/t1.hle" \
		-D "CMAKE_C_COMPILER=$tmp/dist/xcc" --xcc-libc "$tmp/old-libc" > "$tmp/log1" 2>&1; then
	cat "$tmp/log1"
	exit 1
fi
grep -q "rebuilding xcc in $tmp/build/.xcc-host" "$tmp/log1" || { cat "$tmp/log1"; echo "FAIL: missing rebuild message"; exit 1; }
grep -q "using rebuilt xcc: $tmp/build/.xcc-host/tools/xcc/xcc (XCC 9.9)" "$tmp/log1" || { cat "$tmp/log1"; echo "FAIL: missing rebuilt xcc message"; exit 1; }
grep -q -- "--libc-dir $tmp/src/tools/xcc/libc" "$tmp/rebuilt_args.log" || { cat "$tmp/rebuilt_args.log"; echo "FAIL: synced libc not passed"; exit 1; }
grep -q -- "--cbcaot $tmp/dist/cbcaot" "$tmp/rebuilt_args.log" || { cat "$tmp/rebuilt_args.log"; echo "FAIL: cbcaot not forwarded"; exit 1; }
# --syslib is xcc's own: no cc takes it, and without it xcc's library leaves out the names that are not of standard C
for l in bundled rebuilt; do
	grep -qx -- "--syslib" "$tmp/${l}_args.log" || { cat "$tmp/${l}_args.log"; echo "FAIL: the $l xcc got no --syslib"; exit 1; }
done
kit1=$(sed -n 's/^== made //p' "$tmp/log1" | tail -n 1)
[ "$("$kit1")" = "kit built ok" ] || { echo "FAIL: bad kit1 output"; exit 1; }

# 2. Build t2.hle: must reuse cached .xcc-host/tools/xcc/xcc without rebuilding xcc again.
if ! "$builder" --src "$tmp/src" --build t1 hle --out "$tmp/build/t2.hle" \
		-D "CMAKE_C_COMPILER=$tmp/dist/xcc" --xcc-libc "$tmp/old-libc" > "$tmp/log2" 2>&1; then
	cat "$tmp/log2"
	exit 1
fi
if grep -q "rebuilding xcc in" "$tmp/log2"; then
	cat "$tmp/log2"
	echo "FAIL: rebuilt xcc unnecessarily on second console"
	exit 1
fi
grep -q "using rebuilt xcc: $tmp/build/.xcc-host/tools/xcc/xcc (XCC 9.9)" "$tmp/log2" || { cat "$tmp/log2"; echo "FAIL: did not reuse rebuilt xcc"; exit 1; }

# 3. When bundled xcc is newer than tools/xcc sources, no rebuild happens.
rm -rf "$tmp/build/.xcc-host"
touch -t 202001010000 "$tmp/src/tools/xcc/CMakeLists.txt" "$tmp/src/tools/xcc/src/main.lisp" "$tmp/src/tools/xcc/rebuilt_xcc.c"
touch -t 202501010000 "$tmp/dist/xcc"
if ! "$builder" --src "$tmp/src" --build t1 hle --out "$tmp/build/t3.hle" --configure-only \
		-D "CMAKE_C_COMPILER=$tmp/dist/xcc" > "$tmp/log3" 2>&1; then
	cat "$tmp/log3"
	exit 1
fi
if grep -q "rebuilding xcc\|using rebuilt xcc" "$tmp/log3"; then
	cat "$tmp/log3"
	echo "FAIL: triggered rebuild when bundled xcc is newer"
	exit 1
fi

# 3b. With xcc.srcid beside the bundled xcc the content decides, not the times: the same sources with newer times make
# no rebuild, another content with older times makes one, which the next build reuses.
rm -rf "$tmp/build/.xcc-host"
for f in tools/xcc/CMakeLists.txt tools/xcc/src/main.lisp tools/xcc/rebuilt_xcc.c; do
	printf '%s  %s\n' "$(sha256sum "$tmp/src/$f" | cut -d' ' -f1)" "$f"
done > "$tmp/dist/xcc.srcid"
touch -t 202001010000 "$tmp/dist/xcc"
touch "$tmp/src/tools/xcc/CMakeLists.txt" "$tmp/src/tools/xcc/src/main.lisp"
# the bundled fake fails on kit.c: a build that keeps it ends with its message
if "$builder" --src "$tmp/src" --build t1 hle --out "$tmp/build/t3b.hle" \
		-D "CMAKE_C_COMPILER=$tmp/dist/xcc" > "$tmp/log3b" 2>&1; then
	cat "$tmp/log3b"
	echo "FAIL: 3b: not built by the bundled xcc"
	exit 1
fi
if grep -q "rebuilding xcc\|using rebuilt xcc" "$tmp/log3b"; then
	cat "$tmp/log3b"
	echo "FAIL: rebuilt xcc from the sources it was made from, whose times are newer"
	exit 1
fi
echo ';; changed' >> "$tmp/src/tools/xcc/src/main.lisp"
touch -t 201901010000 "$tmp/src/tools/xcc/CMakeLists.txt" "$tmp/src/tools/xcc/src/main.lisp" "$tmp/src/tools/xcc/rebuilt_xcc.c"
for n in 3c 3d; do
	if ! "$builder" --src "$tmp/src" --build t1 hle --out "$tmp/build/t$n.hle" \
			-D "CMAKE_C_COMPILER=$tmp/dist/xcc" > "$tmp/log$n" 2>&1; then
		cat "$tmp/log$n"
		exit 1
	fi
	grep -q "using rebuilt xcc" "$tmp/log$n" || { cat "$tmp/log$n"; echo "FAIL: $n: changed source, older times: no rebuilt xcc"; exit 1; }
done
grep -q "tools/xcc/src/main.lisp is not what" "$tmp/log3c" || { cat "$tmp/log3c"; echo "FAIL: the differing file is not named"; exit 1; }
if grep -q "rebuilding xcc in" "$tmp/log3d"; then
	cat "$tmp/log3d"
	echo "FAIL: made the rebuilt xcc again for the same sources"
	exit 1
fi
rm "$tmp/dist/xcc.srcid"

# 3e. What tools/xcc/srcid.cmake writes for this tree is read as this tree's.
if command -v cmake >/dev/null 2>&1; then
	tree=$(cd "$(dirname "$0")/../../.." && pwd)
	cmake -DSRC="$tree" -DOUT="$tmp/dist/xcc.srcid" -P "$tree/tools/xcc/srcid.cmake" > "$tmp/log3e" 2>&1 || { cat "$tmp/log3e"; exit 1; }
	[ "$(grep -c '  tools/xcc/src/main.lisp$' "$tmp/dist/xcc.srcid")" = 1 ] || { echo "FAIL: srcid.cmake names no main.lisp"; exit 1; }
	(cd "$tree" && sha256sum -c --quiet "$tmp/dist/xcc.srcid") || { echo "FAIL: srcid.cmake's sums are not the tree's"; exit 1; }
	rm "$tmp/dist/xcc.srcid"
else
	echo "xcc_rebuild.sh: 3e is not run: no cmake"
fi

# 3f. When the xcc rebuild fails, the error names the packaged commit, the tree commit and the tree that builds.
rm -rf "$tmp/src_fail"
mkdir -p "$tmp/src_fail/src/sys/t1" "$tmp/src_fail/tools/xcc/src" "$tmp/src_fail/tools/xcc/libc"
cp "$tmp/src/CMakeLists.txt" "$tmp/src_fail/CMakeLists.txt"
cp "$tmp/src/kit.c" "$tmp/src_fail/kit.c"
cp -R "$tmp/src/src/sys/t1/." "$tmp/src_fail/src/sys/t1/"
cp "$tmp/src/tools/xcc/CMakeLists.txt" "$tmp/src_fail/tools/xcc/CMakeLists.txt"
cp "$tmp/src/tools/xcc/src/main.lisp" "$tmp/src_fail/tools/xcc/src/main.lisp"
cp -R "$tmp/src/tools/xcc/libc/." "$tmp/src_fail/tools/xcc/libc/"
printf 'this is not valid C\n' > "$tmp/src_fail/tools/xcc/rebuilt_xcc.c"
mkdir -p "$tmp/src_fail/.git/refs/heads"
printf 'bbbb111122223333444455556666777788889999\n' > "$tmp/src_fail/.git/refs/heads/main"
printf 'ref: refs/heads/main\n' > "$tmp/src_fail/.git/HEAD"
printf 'aaaa111122223333444455556666777788889999\n' > "$tmp/dist/xcc.commit"
printf '%064d  %s\n' 0 "tools/xcc/CMakeLists.txt" > "$tmp/dist/xcc.srcid"
rm -rf "$tmp/build/.xcc-host"
if "$builder" --src "$tmp/src_fail" --build t1 hle --out "$tmp/build/t3f.hle" \
		-D "CMAKE_C_COMPILER=$tmp/dist/xcc" > "$tmp/log3f" 2>&1; then
	cat "$tmp/log3f"
	echo "FAIL: 3f: rebuild failure exited zero"
	exit 1
fi
grep -q "aaaa111122223333444455556666777788889999" "$tmp/log3f" || { cat "$tmp/log3f"; echo "FAIL: 3f: missing packaged commit"; exit 1; }
grep -q "bbbb111122223333444455556666777788889999" "$tmp/log3f" || { cat "$tmp/log3f"; echo "FAIL: 3f: missing tree commit"; exit 1; }
grep -q "builds with the packaged xcc" "$tmp/log3f" || { cat "$tmp/log3f"; echo "FAIL: 3f: missing hint"; exit 1; }
rm -f "$tmp/dist/xcc.srcid" "$tmp/dist/xcc.commit"

# 3g. An Android package has nothing beside xcc: tools/dist/apkxcc.sh puts the two files into the library's folder, which
# the app gives as --xcc-libc. The same sources with newer times make no rebuild, and a failed one names the commit.
dist=$(cd "$(dirname "$0")/../../dist" && pwd)
printf 'cccc111122223333444455556666777788889999\n' > "$tmp/apk.commit"
printf 'int libc_part;\n' > "$tmp/old-libc/part.c"
for f in tools/xcc/CMakeLists.txt tools/xcc/src/main.lisp tools/xcc/rebuilt_xcc.c; do
	printf '%s  %s\n' "$(sha256sum "$tmp/src/$f" | cut -d' ' -f1)" "$f"
done > "$tmp/apk.srcid"
if sh "$dist/apkxcc.sh" "$tmp/old-libc" "$tmp/none.srcid" "$tmp/apk.commit" "$tmp/apk" 2> "$tmp/log3g"; then
	echo "FAIL: 3g: packed without xcc.srcid"
	exit 1
fi
sh "$dist/apkxcc.sh" "$tmp/old-libc" "$tmp/apk.srcid" "$tmp/apk.commit" "$tmp/apk"
[ "$(cat "$tmp/apk/libc.txt")" = "$(printf 'part.c\nxcc.commit\nxcc.srcid')" ] || { cat "$tmp/apk/libc.txt"; echo "FAIL: 3g: the package's names"; exit 1; }
touch -t 202001010000 "$tmp/dist/xcc"
touch "$tmp/src/tools/xcc/CMakeLists.txt" "$tmp/src/tools/xcc/src/main.lisp"
rm -rf "$tmp/build/.xcc-host"
if "$builder" --src "$tmp/src" --build t1 hle --out "$tmp/build/t3g.hle" --xcc-libc "$tmp/apk/libc" \
		-D "CMAKE_C_COMPILER=$tmp/dist/xcc" > "$tmp/log3g" 2>&1; then
	cat "$tmp/log3g"
	echo "FAIL: 3g: not built by the packaged xcc"
	exit 1
fi
if grep -q "rebuilding xcc\|using rebuilt xcc" "$tmp/log3g"; then
	cat "$tmp/log3g"
	echo "FAIL: 3g: rebuilt xcc from the sources it was made from"
	exit 1
fi
printf '%064d  %s\n' 0 "tools/xcc/CMakeLists.txt" > "$tmp/apk/libc/xcc.srcid"
if "$builder" --src "$tmp/src_fail" --build t1 hle --out "$tmp/build/t3g.hle" --xcc-libc "$tmp/apk/libc" \
		-D "CMAKE_C_COMPILER=$tmp/dist/xcc" > "$tmp/log3g" 2>&1; then
	cat "$tmp/log3g"
	echo "FAIL: 3g: rebuild failure exited zero"
	exit 1
fi
grep -q "packaged xcc commit: cccc111122223333444455556666777788889999" "$tmp/log3g" || { cat "$tmp/log3g"; echo "FAIL: 3g: the packaged commit is not named"; exit 1; }

# 4. cmk.c execute_process wrapping with __gui_cc_runkit=1 + __gui_xcc_libc + __gui_xcc_cbcaot
cat > "$tmp/echo_self" <<'EOF'
#!/bin/sh
printf '%s' "$*"
EOF
chmod +x "$tmp/echo_self"

cat > "$tmp/runkit.cmake" <<EOF
set(CMAKE_COMMAND "$tmp/echo_self")
set(CMAKE_C_COMPILER "/fake/xcc.so")
set(__gui_cc_runkit "1")
set(__gui_xcc_libc "/fake/libc")
set(__gui_xcc_cbcaot "/fake/cbcaot")
execute_process(COMMAND \${CMAKE_C_COMPILER} -o a.out a.c OUTPUT_VARIABLE out RESULT_VARIABLE rc)
if(NOT rc EQUAL 0)
    message(FATAL_ERROR "runkit rc=\${rc}")
endif()
if(NOT out STREQUAL "--run-kit /fake/xcc.so -o a.out a.c --libc-dir /fake/libc --cbcaot /fake/cbcaot")
    message(FATAL_ERROR "runkit got: \${out}")
endif()
EOF
"$builder" -P "$tmp/runkit.cmake" > "$tmp/log4" 2>&1 || { cat "$tmp/log4"; exit 1; }
