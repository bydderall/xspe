# Native Lisp GUI (Console OS)

`tools/gui/src/` is xspe's native GUI: a 3DS-inspired flat Console OS written in
static Common Lisp, lowered to C99 by `ctil`, with zero SDL 3 and zero FreeType
dependencies. The CMake target names (`xspe_xmb_lisp`, `XSPE_XMB_RELEASE`) and
internal package name (`:gui.xmb`) remain from when it started as a Lisp rewrite
of the C cross-bar GUI (`tools/gui/xmb.c`). Linux, macOS, Windows, and Android
release archives (`tools/dist/dist.sh`) ship it as `xspe` (`xspe-x11`,
`xspe-wayland`), `xspe`, `xspe.exe`, and `xspe.apk` (`libxspe_xmb_lisp.so`)
beside `xmbtools` / `libxspe_cli.so`.

Enable `XSPE_BUILD_XMB_LISP` in a kit build with a native window and input
host. For example, from the repository root on Linux with Vulkan and X11:

```sh
cmake -S . -B build -G Ninja -DXSPE_MACHINE=ps3 -DXSPE_GPU=vk \
    -DXSPE_WITH_SDL3=OFF -DXSPE_BUILD_XMB_LISP=ON
cmake --build build --target xspe_xmb_lisp
build/tools/gui/src/xspe_xmb_lisp . xspe.conf
```

The two optional arguments are the browser's root and the settings' file. Without
them the menu starts as a player starts it: on `xspe.conf` in the current folder when
it is there, else on the C menu's file, `$XDG_CONFIG_HOME/xspe/xmb.cfg` or
`~/.config/xspe/xmb.cfg` (on Windows with no `HOME`, `%APPDATA%/xspe/xmb.cfg`), else on
a new `xspe.conf`, where a system has no such folder, as a console. The browser starts
in the user's own folder and goes up to the root of it all. Below, `xspe.conf` stands
for that file. A save writes it whole beside itself and renames it, and keeps what
another menu or an editor changed in it meanwhile, but for what was changed here too.
Left and right switch categories.
Use up and down to select a row, Enter to open it, and Escape to return or
quit. Activating a game row resolves its kit path (`kit.<machine>` in
`xspe.conf`, else a sibling `kit.<machine>[.<model>][.<mode>]` executable), adds
the machine's options out of `xspe.conf` (`opt.<machine>.<mode>.<option>`, the C
menu's keys) and either launches it via `host-exec-run` or writes a cross-platform `machine`/`kit`/`game`
handoff file when `--launch-out PATH` (or `launch.out` in `xspe.conf`) is set.

## On Linux

Linux releases lower the Lisp menu to C once per backend (`linux_x11` and
`linux_wayland`, or the `*_evdev` variants) with zero SDL 3 and zero FreeType
dependencies (`release.cmake`, `tools/dist/dist.sh`):

```sh
cmake -S . -B build -G Ninja -DXSPE_MACHINE=cbc -DXSPE_XMB_RELEASE="linux_x11;linux_wayland"
cmake --build build --target xspe_xmb_release
```

This emits `build/xmb-linux_x11/{menu,builder}.rsp` and
`build/xmb-linux_wayland/{menu,builder}.rsp` (`tools/dist/dist.sh` compiles
them into `xspe-x11`, `xspe-wayland`, and `xmbtools`). Compiling those response
files with `xcc` is not ready yet (`#6851`; see [docs/run.md](../../../docs/run.md)).

- `xspe-x11` speaks raw X11 wire protocol (`x11_raw` + `x11_raw_hidraw`, zero
  libX11/libxcb/SDL 3/FreeType) and `xspe-wayland` speaks raw Wayland wire
  protocol (`wayland_raw` + `wayland_raw_hidraw`, zero libwayland-client/SDL 3/
  FreeType). The `xspe` launcher picks `xspe-wayland` when `WAYLAND_DISPLAY` is
  set, else `xspe-x11`.
- Fonts are loaded directly from system TrueType files via `src/lib/truetype.lisp`
  (or `ui.font`/`ui.font.bold`, falling back to the 5 by 8 bitmap font).
- "Make it" and "Update xspe sources" use `xmbtools` in the same folder.

## On Windows

A build by a Windows toolchain takes the same option. A release is made on another
system: the menu is lowered to C there, once for every CPU, and the target's compiler
makes the programs of it (`release.cmake`).

```sh
cmake -S . -B build -G Ninja -DXSPE_MACHINE=cbc -DXSPE_XMB_RELEASE=windows
cmake --build build --target xspe_xmb_release
```

This emits `build/xmb-windows/{menu,builder}.rsp` (`tools/dist/dist.sh` compiles
them into `xspe.exe` and `xmbtools.exe`). Compiling those response files with
`xcc` is not ready yet (`#6851`; see [docs/run.md](../../../docs/run.md)).

What each needs beside itself:

- `xspe.exe` needs nothing but Windows: `kernel32`, `user32`, `gdi32`, the Universal C
  Runtime, and `xinput1_4.dll` for the pads where it is there. The compiler's own
  runtime is linked in.
- Its letters are Windows' own, read in place: `C:/Windows/Fonts/segoeui.ttf` and
  `segoeuib.ttf`, else `ui.font` and `ui.font.bold`. With neither, they are the menu's
  5 by 8 dots, ASCII alone, and the log says so.
- "Make it" and "Update xspe sources" need `xmbtools.exe` in the same folder. Without
  it both rows are grey and say so. The sources need libgit2 in it, which the caller
  links (`XSPE_HAVE_LIBGIT2`), and an emulator needs a C compiler: a system's own or
  xspe's `xcc`.

## Touch

The raw RGBA touch controller overlay (`src/lib/touch.lisp`, shared by both the
cross-bar and every console kit presenter) draws hollow 1-2 px geometric
outlines (D-pad, A/B/X/Y, L/R, Select, Menu, Start) with zero SDL and zero
alpha-blending passes, only when enabled (`--touch-overlay` or
`touch.overlay=on|1`) or after the first touch in auto mode (`touch.overlay=auto`,
enabled by default on Android kits and interactive XMB runs). On Android, build
the opt-in `xspe_xmb_lisp_apk` target to package `libxspe_xmb_lisp.so` as
`dev.xspe.xmb` (`tools/gui/src/xmb.apk`) via `tools/android/apk.sh`.

The scanner reads the configured folders at startup and after adding a folder.
It skips hidden names and visits two levels below each root. Limits per scan
are 128 directories, 8192 directory queries and 256 matching paths. A limit
or access failure appears in a note above the last line. The extension
memberships, the kinds of games and the 5 by 8 bitmap glyphs come from the
existing frontend at configure time.

On the PS3 (`XSPE_PLATFORM=lv2`, `CMakeLists.txt`) the bar is the menu of a folder with
kits: `bar.self`, which a small `EBOOT.BIN` starts (`tools/lv2/launch.c`). Cross
opens a row and circle returns. A game starts its kit (`kit.gba`) in the place of
the bar, and the kit's end, or L3 and R3 held for a second in it, starts the bar
again (docs/ps3-host.md).

## A machine's page

A press on a machine opens its page: its modes, its emulator, its games, its
graphics drivers, its own options and what it is. The menu names no machine and no
option. The build reads them out of the machines' descriptions (`machine.cmake`,
and the `DEFINE-MACHINE-OPTIONS` form in `main.lisp`) into tables of the program,
so a system with none of xspe's sources shows the same page. A machine that gets an
option gets its row with the next build.

"Make it" runs xspe's own builder beside the menu (`making.lisp`): the C menu's, as
the program `xmbtools`, which CMake builds into the menu's folder on a computer that
can make programs for itself. The menu looks for it there, then in the sources'
`tools/gui`, or takes `builder=FILE` from `xspe.conf`. The sources are the working
folder or one above it, the menu's own folder or one above it, or `src=FOLDER`. The
build goes to `<sources>/build-kit/<machine>.<mode>`, where both menus find each
other's emulators, and its `gui/log.txt` has every line that Messages shows. One
emulator is made at a time, and the menu stays in use meanwhile. Where there is no
compiler, no sources or no builder, the row is grey and says so.

The same builder fetches the sources and brings them up to date, in Settings
(`sources.lisp`): "Download" where there are none, into `src=FOLDER` or where the
builder would put them, else "Update", and "Sources branch" for the branch that they
follow (`sync.branch`, `main` without it). It needs libgit2, which CMake takes where
pkg-config knows it; a builder without it leaves both rows grey. A folder with changes
or commits of the user's own is not touched, and the row says so.

A computer's memory, cards and disks are rows too (`own.lisp`), and a copy of all
choices can be kept as a machine of the user's own, `mine.N`. The keys are the C
menu's. A disk marked to be committed is committed by the next run only while it has
the file that it had when it was marked, by its size and the time of its last change; the
row and Messages say why when it is not. A disk with both keys, `--hdX` and
`--hdX-rw`, has the image of the second one, in its row, for its mark and for the run.
The mark goes out of the settings before the run. When they can't be written, nothing
is committed, the mark stays, and Messages says why.

An option that only another build has is grey, and names the switch. A build says its
switches in `gen/build.lisp` beside the emulator, as for the C menu; one that says
nothing counts as having none. A value that such a row has in the settings already is
not given to the emulator, which would end at once, and it can be cleared. One that a mode
cannot do without stands first and says "Needed"; a game is not started without it.

## The look

The menu renders a declarative 3DS-inspired flat Console OS (`theme.lisp` and
`look.lisp`) with zero SDL, zero FreeType, zero blur, and zero runtime
allocations. It splits the viewport into four flat regions:

- a slim top status bar with live non-blocking build/sync chips, the `xspe`
  mascot, and host input/video tags;
- a dedicated top screen with a 3-emblem radial showcase and kit summary card on
  HOME, or a hardware plaque and SIMM memory-bank diagram on machine pages;
- a bottom screen with an applet icon strip (or Material 3 bottom navigation bar
  on upright phones), a 2-row or 3-row square tile grid on HOME, and flat-row
  option cards with inline steppers on sub-screens;
- a footer bar with a notched page scrubber on HOME and a 3-column action bar on
  sub-screens.

Themes are declared at compile time in `theme.lisp` (`Auto (OS)`, `Daylight`,
`Plum Dark`, `OS Dark`, `OS Light`, and `High Contrast`), and `host-ui-prefs`
probes native OS dark mode, high contrast, reduced motion, and text scale across
Linux/FreeBSD, Windows, macOS/iOS, and Android. Look exposes `Library layout`
(`Grid` / `Compact`), `Colour vision` (`Default`, `High Contrast`,
`Deuteranopia`, `Tritanopia`), `Motion` (`Auto (OS)`, `Reduced`, `Slow (2x)`),
and `Text scale` (`Auto (OS)`, `100%`, `115%`, `130%`). Flat solid fills are the
default ground (`ui.bg=flat`) for sub-millisecond software rendering.

| File | Role |
|---|---|
| `canvas.lisp` | the picture in memory: boxes, rounded frames, lines, discs, rings, triangles, blended in integers (routes into `guilist.lisp` when a GPU host is active) |
| `guifmt.lisp` | canonical host-neutral little-endian RGBA8 `deftexfmt` loaded before presenters |
| `guilist.lisp` | flat static 2D display list and lazy RGBA8 glyph atlas for hardware-accelerated GUI rendering (`*dl-active*`, batch coalescing, mid-frame flush hook) |
| `guigfx.lisp` | four host-neutral `core:grv` shaders (vertex, solid, rounded/bordered SDF, tinted RGBA8 texture/atlas) and compile-time `core:gfx` presenter bridge across Vulkan, DX12, Metal 4, RSX, and raw GPU hosts |
| `theme.lisp` | compile-time declarative colour tokens (`defthemes`) and console tile palettes (`defpalettes`) |
| `art.lisp` | pure-Lisp local cover, icon, and top-screen banner LRU cache (PNG/JPEG, local ES-DE `media/`, ISO `ICON0`/`PIC1`, GameCube `opening.bnr`, 3DS `.3dsx` SMDH, disc/cue/CHD system sniffing, bilinear scaling) |
| `artfetch.lisp` | opt-in non-blocking artwork fetcher (unified across all consoles: optional `art.sgdb.key` SteamGridDB v2 heroes and square grids, LaunchBox GamesDB widest Banner, Square, Clear Logo, and Fanart fallback, GameTDB disc IDs, Libretro Thumbnails + fuzzy HTML index match) using child slot 3 |
| `icons.lisp` | geometric signs, 8 game emblem crests, top-screen banner watermarks, and the `xspe` mascot |
| `letters.lisp` | words in the machine's own fonts (`src/lib/truetype.lisp`), each glyph drawn once a size and kept |
| `ground.lisp` | optional wave and gradient backdrops when `ui.bg` asks for them |
| `machines.cmake` | the machines, their groups, modes and graphics drivers, out of each `machine.cmake` at build time |
| `optiongen.lisp` | each machine's own options, out of its `DEFINE-MACHINE-OPTIONS` form at build time |
| `system.lisp` | what each system has, and the sentence for a row without it |
| `rows.lisp` | the table of rows that the picture, the keys, a press and the text cases read |
| `kits.lisp` | the emulators that are here, and the options that each takes |
| `making.lisp` | the builder beside the menu, the messages |
| `sources.lisp` | xspe's sources fetched and brought up to date, and their branch |
| `lists.lisp` | what the lists hold, the settings, the look, the dialogs, what the keys do |
| `own.lisp` | a machine's memory, cards and disks, and the user's own machines |
| `machine.lisp` | a machine's page |
| `words.lisp` | a line put together from parts |
| `look.lisp` | the flat Console OS layout, status bar, 3DS top screen, applet strip, tile grid, flat rows, and dialogs |
| `parts.lisp` | what a picture's time goes to, while the start measures |
| `splash.lisp` | the mark of the start, which stands for a second |
| `screen.lisp` | the picture as a whole: size, fonts, ground, the choice of the start |

The picture has the window's own dots. Where one with the wave takes longer
than a frame of a 60 Hz screen, the ground is the plain one with two waves;
where that takes longer too, the picture is made smaller and scaled up. The
first start measures it behind xspe's mark, before the menu shows, and what the
menu comes in with stays. The log says what a picture took and its parts:
ground, waves, letters, signs, the rest of the look, its way to the screen.
A file beside the configuration, with `.look` behind its name, keeps the choice
for the next start and under it what was measured. The next start measures again
only for another window size, commit, presenter or other settings here, or when
that file is deleted. A program from a tree with changes, or from no checkout,
keeps nothing. The settings overrule it:

- `ui.bg`: `auto`, `wave`, `waves` (the plain ground), `gradient` or `flat`.
- `ui.rscale`: `auto`, `100`, `75` or `50`, the picture's share of the window.
- `ui.font` and `ui.font.bold`: a TrueType file each. Else the first of the
  usual places that has one is taken; with none, the letters are the 5 by 8
  ones, ASCII alone, and the log says so.

It is drawn again when something of it changes, and 30 times a second while the
ground moves.

Select `XSPE_GPU=vk`, `rsx`, `dx12`, `mtl`, `amdgpu`, `adreno` or `sw` for the
Lisp frontend (`CMakeLists.txt`). GPU presenters (`vk`, `dx12`,
`mtl`, `rsx`, `amdgpu`) render the 2D display list directly through `core:gfx`
and `core:grv` shaders (`guilist.lisp`, `guigfx.lisp`), while `XSPE_GPU=sw` and
headless unit tests keep direct software canvas rasterisation (`canvas.lisp`).
On Android the app target produces `libxspe_xmb_lisp.so` for the native
activity. The `adreno` backend uses KGSL scanout with the kit's matching device
model and window host.

For a single offscreen frame with Vulkan or software presentation, supply an
existing output directory as the final argument:

```sh
build/tools/gui/src/xspe_xmb_lisp --headless . xspe.conf /tmp
```
