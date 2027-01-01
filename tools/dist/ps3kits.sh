#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
# ps3kits.sh - the kits of the PS3's package (tools/dist/ps3.sh), and which machines have one. The build says so, and no
# list: a machine is in the package when
#   1. it configures for the console (XSPE_PLATFORM=lv2), which a skeleton doesn't;
#   2. the build can say where its memory has RAM there, and that is no more than the console has (gen/lv2parts.h, out of
#      the machine's own descriptions: src/core/guestram.lisp). A machine that is missing for this lacks OWN-STAGING;
#   3. the linked kit fits into what LV2 gives a program (tools/lv2/lv2pack.py check, which each link asks).
#
# usage: ps3kits.sh list WORK [JOBS]           the machines of 1 and 2, one a line; on stderr each other one and why
#        ps3kits.sh menu MACHINE WORK OUT [JOBS]  OUT/bar.elf and OUT/launch.elf: the menu and what starts it, which are
#                                              programs of a build for any MACHINE
#        ps3kits.sh kit MACHINE WORK OUT [JOBS]   its kit, OUT/kit.<machine>.elf. Status 3: it was made and doesn't fit
#                                              (3), which is no error of the build
#        ps3kits.sh all WORK OUT [JOBS]           the menu, and the kit of every machine
#
# The environment: PS3_CC and PS3_LLD (a clang with PowerPC and its ld.lld: clang, ld.lld), PS3_TREE (the sources: this
# script's), PS3_CMAKE (more options for each configure), PS3_KITS ("gba n64": these alone for "all", for a trial).
set -eu
: "${PS3_CC:=clang}" "${PS3_LLD:=ld.lld}" "${PS3_CMAKE:=}" "${PS3_TREE:=$(cd "$(dirname "$0")/../.." && pwd)}"
die() {
	echo "ps3kits.sh: $*" >&2
	exit 1
}
for t in "$PS3_CC" "$PS3_LLD" cmake python3; do
	command -v "$t" >/dev/null 2>&1 || die "$t is not on the PATH"
done
gen=
if command -v ninja >/dev/null 2>&1; then gen='-G Ninja'; fi

# clang compiles the kit's C: xcc makes no program for LV2 yet (docs/ps3-host.md, "Build configuration").
# The card is the build's to choose too: the RSX for a machine that says it draws with it (cmake/gpudefault.cmake)
configure() { # configure MACHINE FOLDER [OPTION...]
	m=$1 b=$2
	shift 2
	# shellcheck disable=SC2086
	cmake --fresh -S "$PS3_TREE" -B "$b" $gen -DCMAKE_C_COMPILER="$PS3_CC" -DCMAKE_BUILD_TYPE=Release -DXSPE_PLATFORM=lv2 \
		-DXSPE_KIT_CC=cc -DXSPE_MACHINE="$m" -DXSPE_ENABLE_TESTING=OFF \
		-DXSPE_LLD="$(command -v "$PS3_LLD")" $PS3_CMAKE "$@"
}

# the reason in a failed configure's or build's log, on one line: of what ctil said, the last
why() { # why LOG
	awk '/^CMake Error/ { on = 1; next } on && /^Call Stack/ { exit } on' "$1" | tr '\n' ' ' |
		sed "s#$PS3_TREE/##g; s/  */ /g; s/^ //; s/^.*ctil: //; s/: (ERROR .*//" | cut -c1-300
}

ask() { # ask WORK MACHINE...: each in turn of one folder, so that ctil is built once
	w=$1
	shift
	mkdir -p "$w"
	for m in "$@"; do
		rm -f "$w/b/gen/lv2parts.h"
		if ! configure "$m" "$w/b" >"$w/log" 2>&1; then
			echo "ps3kits.sh: no $m: it doesn't configure: $(why "$w/log")" >&2
		elif ! cmake --build "$w/b" --target gen/lv2parts.h >"$w/log" 2>&1; then
			grep -q '^CMake Error at .*tools/isagen/buildgen.cmake' "$w/log" || {
				tail -n 20 "$w/log" >&2
				die "$m: the build failed before it could say the machine's memory"
			}
			echo "ps3kits.sh: no $m: $(why "$w/log")" >&2
		else
			echo "$m" >>"$w/yes"
		fi
	done
}

list() { # list WORK JOBS
	rm -rf "$1/ask"
	mkdir -p "$1/ask"
	# the machines as cmake/machine.cmake finds them, dealt out to JOBS folders
	(cd "$PS3_TREE/src/sys" && ls -d ./*/machine.cmake ./*/*/machine.cmake) | sed 's#^\./##; s#/machine.cmake$##' | sort >"$1/ask/all"
	i=0 pids=
	while [ "$i" -lt "$2" ]; do
		i=$((i + 1))
		# shellcheck disable=SC2046
		ask "$1/ask/$i" $(awk -v n="$2" -v i="$i" 'NR % n == i % n' "$1/ask/all") &
		pids="$pids $!"
	done
	for p in $pids; do wait "$p" || exit 1; done
	cat "$1"/ask/*/yes 2>/dev/null | sort >"$1/ask/list"
	[ -s "$1/ask/list" ] || die "the build takes no machine for the console"
	cat "$1/ask/list"
}

build() { # build MACHINE FOLDER JOBS TARGET...: 3 when the linked program is more than a console loads
	m=$1 b=$2 jobs=$3
	shift 3
	for t in "$@"; do
		cmake --build "$b" --target "$t" -j "$jobs" >>"$b.log" 2>&1 && continue
		if grep -q '^lv2pack.py: .*past the .* LV2 gives a program' "$b.log"; then
			echo "ps3kits.sh: no $m: $(grep -m 1 '^lv2pack.py: ' "$b.log")" >&2
			return 3
		fi
		grep -nE "error|undefined" "$b.log" | head -n 20 >&2
		tail -n 20 "$b.log" >&2
		die "$m: $t: the build failed"
	done
}

fresh() { # fresh MACHINE FOLDER [OPTION...]
	mkdir -p "$2"
	configure "$@" >"$2.log" 2>&1 || {
		tail -n 20 "$2.log" >&2
		die "$1: the configure failed"
	}
}

menu() { # menu MACHINE WORK OUT JOBS
	b=$2/menu
	# the menu's pictures are the processor's, whatever card the machine has
	fresh "$1" "$b" -DXSPE_BUILD_XMB_LISP=ON -DXSPE_GPU=sw
	build "$1" "$b" "$4" xspe_xmb_lisp xspe_ps3_launch
	mkdir -p "$3"
	cp "$b/tools/gui/src/xspe_xmb_lisp.elf" "$3/bar.elf"
	cp "$b/tools/gui/src/launch/launch.elf" "$3/launch.elf" || die "$3: the menu can't be put there"
}

kit() { # kit MACHINE WORK OUT JOBS
	name=${1##*/} b=$2/kit-${1##*/}
	fresh "$1" "$b" -DXSPE_BUILD_XMB_LISP=OFF
	build "$1" "$b" "$4" kit || return $?
	made=
	for k in "$b"/kit."$name".*.elf; do made=$k; done
	[ -f "$made" ] || die "$1: the build left no kit.$name.*.elf"
	mkdir -p "$3"
	cp "$made" "$3/kit.$name.elf" || die "$3: the kit can't be put there"
	echo "ps3kits.sh: $1: $(sed -n 's/^-- GPU host: XSPE_GPU=auto resolves to //p' "$b.log"); $(grep -m 1 '^lv2pack.py: ' "$b.log" | sed 's/.*elf: //')" >&2
}

case ${1:-} in
list)
	[ $# -ge 2 ] || die "usage: ps3kits.sh list WORK [JOBS]"
	list "$2" "${3:-2}"
	;;
menu | kit)
	[ $# -ge 4 ] || die "usage: ps3kits.sh $1 MACHINE WORK OUT [JOBS]"
	"$1" "$2" "$3" "$4" "${5:-2}"
	;;
all)
	[ $# -ge 3 ] || die "usage: ps3kits.sh all WORK OUT [JOBS]"
	ms=${PS3_KITS:-$(list "$2" "${4:-2}")}
	for m in $ms; do
		[ -f "$3/bar.elf" ] || menu "$m" "$2" "$3" "${4:-2}"
		rc=0
		(kit "$m" "$2" "$3" "${4:-2}") || rc=$?
		[ $rc = 0 ] || [ $rc = 3 ] || exit $rc
	done
	;;
*) die "usage: ps3kits.sh list|menu|kit|all ... (the head of the file)" ;;
esac
