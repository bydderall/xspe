# SPDX-License-Identifier: GPL-3.0-or-later
# ps3.sh - the PS3's package, which tools/dist/dist.sh reads for the target ps3-ppc64: the Lisp menu and a kit of each
# machine that the build takes for the console (ps3kits.sh says how it is asked), in one title on the console's home menu
# (docs/ps3-host.md, "The program's folder"). It needs dist.sh's tree, work, stage, jobs, cache, full, short and its
# functions; it leaves xspe.pkg, LICENSE and README in $stage.
#
# The environment: PS3_KITS_DIR (the folder of ps3kits.sh's bar.elf, launch.elf and kit.*.elf, made before; else they are
# made here, which takes an hour and more), ps3kits.sh's own, and PS3DEV (an unpacked ps3dev, whose make_self and
# make_self_npdrm sign; else the pin, on a Linux x86-64 machine).
# shellcheck disable=SC2154
for t in python3 rsvg-convert; do
	command -v "$t" >/dev/null 2>&1 || die "$target: $t is not on the PATH"
done
if [ -z "${PS3DEV:-}" ]; then
	PS3DEV=$(unpack_tar ps3dev "$cache/ps3dev/ps3dev-$(pinned ps3dev version)")
fi
id=XSPE00000
if [ -z "${PS3_KITS_DIR:-}" ]; then
	PS3_KITS_DIR=$work/ps3-made
	PS3_TREE=$tree sh "$tree/tools/dist/ps3kits.sh" all "$work/ps3" "$PS3_KITS_DIR" "$jobs" || die "$target: no kits"
fi
ps3_files='' ps3_names=''
for k in "$PS3_KITS_DIR"/kit.*.elf; do
	[ -f "$k" ] || die "$target: no kit in $PS3_KITS_DIR"
	n=${k##*/kit.} n=${n%.elf}
	ps3_files="$ps3_files --file kit.$n.self=$k" ps3_names="$ps3_names $n"
done
echo "dist.sh: $target: the menu and the kits of$ps3_names"
printf '/dev_hdd0/game/%s/USRDIR/bar.self' "$id" >"$work/start.txt"
# the icon: the mascot on the ground of the other packages, 320 x 176
cat >"$work/icon.svg" <<EOI
<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" width="320" height="176">
<rect width="320" height="176" fill="#1b1b1f"/><image x="72" y="0" width="176" height="176" xlink:href="mascot.svg"/></svg>
EOI
cp "$tree/dist/mascot.svg" "$work/mascot.svg"
rsvg-convert -w 320 -h 176 -f png -o "$work/ICON0.PNG" "$work/icon.svg"
# shellcheck disable=SC2086
python3 "$tree/tools/lv2/lv2pack.py" pkg --id "$id" --title xspe --icon "$work/ICON0.PNG" --sign "$PS3DEV/bin" \
	--file bar.self="$PS3_KITS_DIR/bar.elf" $ps3_files --file start.txt="$work/start.txt" "$PS3_KITS_DIR/launch.elf" \
	"$stage/xspe.pkg"
cp "$tree/COPYING" "$stage/LICENSE"
cat >"$stage/README" <<EOR
xspe $short for $target

xspe is a meta-recompiler: it makes emulators ("kits") from descriptions of
consoles. This archive holds:

  xspe.pkg  xspe for the PS3's home menu: the menu and the kits of
           $ps3_names
  LICENSE   the licence: GPL-3.0-or-later

Installing xspe
---------------

The console needs HEN or a custom firmware. Copy xspe.pkg to the top of a USB
stick with FAT32, or to /dev_hdd0/packages, and install it with the Package
Manager. HEN has to be enabled each time before xspe is started.

Using xspe
----------

xspe lists the games of the folders that its settings name. A game's end, or L3
and R3 held for a second, brings the menu back. The PS button's "Quit Game"
leaves xspe. Its settings are in xspe.conf, in /dev_hdd0/game/$id/USRDIR; what
each run said is there in the files that end in .log. A PS3 makes no kit: the
package has all that it runs.

The source
----------

This build was made from commit $full of
https://github.com/scarletnx/xspe. LICENSE (GPL-3.0-or-later) gives the terms.
$sources_note
EOR
