# Kaypro II for ntvcm

![Turbo Pascal 3 running in the Kaypro II window](turbo.png)

The Kaypro executable includes ntvcm's 8080/Z80 CPU, CP/M BIOS and BDOS.
SDL2 handles the window, keyboard and mouse on all platforms. The emulator
writes directly to an in-memory 80 by 24 terminal using libvterm.
There is no separate ntvcm process. The standalone command-line emulator
has its own build and requires neither SDL2 nor libvterm.

## On-screen keyboard

The Kaypro II keyboard appears below the CRT on startup. Press **F10** to
hide it for a larger screen, or press **F10** again to bring it back.
**F11** toggles fullscreen in either view. Both shortcuts stay in the
frontend. The physical keyboard works in either view.

Click a key to type. Click **Shift** or **Ctrl** before the next key,
or click the modifier again to cancel it. **Caps Lock** stays on until
clicked again. Active modifiers light up in amber. The four arrows send
the same WordStar cursor commands as the physical arrows. The blue
keypad types digits and punctuation independently of Num Lock.

## Linux, WSLg and macOS

Install the build dependencies on Ubuntu with `sudo apt install build-essential pkg-config libsdl2-dev libvterm-dev curl libdigest-sha-perl`. On a Mac with the Xcode command line tools, use `brew install pkg-config sdl2 libvterm`. Linux was tested under WSLg.

From the repository root, build and check the version with

```sh
./kaypro/m.sh
./kaypro/kaypro -V
```

## Windows

Install Visual Studio's C++ tools and Windows SDK. From an x64 developer
prompt or a regular command prompt with Visual Studio installed, run

```bat
kaypro\m.bat
kaypro\kaypro.exe -?
kaypro\kaypro.exe -8 -p tests\TST8080.COM
```

The first build downloads the SDL2 2.32.10 Visual C++ SDK and libvterm
0.3.3 sources to `%LOCALAPPDATA%\ntvcm` and verifies both archives.
To use local copies, set `SDL2_DIR` to the extracted SDK and `VTERM_DIR`
to the libvterm source directory. The build links libvterm statically.
Keep `SDL2.dll` beside `kaypro.exe` when moving the program.

## Running CP/M programs

Both build scripts verify and embed the [81-146A character ROM](https://github.com/ivanizag/kaypro-disassembly/blob/master/chars/81-146a.bin).
For offline builds, put `81-146a.bin` in this directory first.

Run Kaypro from the directory containing your CP/M files. For example,
for Turbo Pascal 3 on Linux or macOS, run

```sh
~/github/ntvcm/kaypro/kaypro -b TURBO.COM
```

On Windows, use the path to your build, for example

```bat
F:\github\ntvcm\kaypro\kaypro.exe -C -b TURBO.COM
```

The GUI accepts ntvcm arguments. Use `-v:k` for Kaypro II escape sequences
or `-v:5` for VT52. The terminal always has 80 columns and 24 rows.
`-C` and `-d` are accepted for compatibility. Use `-f:<file>` for scripted
keystrokes. Help and version requests run in the calling terminal.

Save work and quit inside the guest to return its exit code. Closing
the window stops emulation. For a nonzero guest result, a `-p` report
or a program finishing in under half a second, Kaypro prints the final
screen to the calling terminal.

## Display

The portable C++ renderer uses the [Kaypro II raster layout](https://github.com/mamedev/mame/blob/master/src/mame/kaypro/kaypro_v.cpp) with 80 by 24 cells, seven dots per cell and ten scanlines per row. It models beam intensity, phosphor diffusion, curved glass and edge shading. The optics are an approximation. The original ROM supplies the ASCII glyphs. Block characters and common box corners produced by `-k` are drawn separately. Unsupported extended characters appear as question marks.

## Smoke test

From the repository root run `./kaypro/smoke.sh` on Linux or macOS, or
`pwsh -File kaypro\smoke.ps1` on Windows. On headless Linux with Xvfb and
xauth installed, use `SDL_VIDEODRIVER=x11 xvfb-run -a ./kaypro/smoke.sh`.

The tests build a temporary GUI in isolation, exercise fullscreen and
keyboard visibility, type a character, click Shift and K and verify that
a CP/M program receives its command tail and returns the expected exit code.
