# Kaypro II for ntvcm

![Turbo Pascal 3 running in the Kaypro II window](turbo.png)

## Linux, WSLg and macOS

The SDL2 frontend uses the same CRT renderer and character ROM as the Windows version. It connects to ntvcm over a private pseudoterminal and uses libvterm to read the screen. F11 toggles borderless fullscreen. Quit inside the guest to save work. Closing the window terminates the emulator.

Install the build dependencies on Ubuntu with `sudo apt install build-essential pkg-config libsdl2-dev libvterm-dev curl libdigest-sha-perl`. On a Mac with the Xcode command line tools, use `brew install pkg-config sdl2 libvterm`. Linux was tested under WSLg.

From the repository root, build and check the version with

```sh
./kaypro/m.sh
./kaypro/kaypro -V
```

The build checks the ROM digest and embeds the ROM. To build offline, place `81-146a.bin` in this directory. Keep `ntvcm` beside the frontend or one directory above it. Run the frontend from the directory containing your CP/M files. For example, with the repository under `~/github`, run

```sh
~/github/ntvcm/kaypro/kaypro -b TURBO.COM
```

The terminal always has 80 columns and 24 rows. The launcher accepts the Windows `-C` option for compatibility. Use `-b` for Turbo Pascal and the usual ntvcm terminal translation options for other programs.

After building, run `./kaypro/smoke.sh` from the repository root on macOS or Linux. It builds a temporary frontend and sends synthetic F11 and text events through SDL. It checks fullscreen entry and restoration, CP/M arguments, keyboard handling and the guest exit code. It needs a graphical session. On headless Linux with Xvfb and xauth installed, use `xvfb-run -a ./kaypro/smoke.sh`.

## Windows

Build on Windows with Visual Studio's C++ tools and the Windows SDK. From the ntvcm root run

```bat
kaypro\m.bat
kaypro\kaypro.exe -?
kaypro\kaypro.exe -8 -p tests\TST8080.COM
```

The build uses the existing ntvcm.exe or builds it if absent. It downloads the [81-146A character ROM](https://github.com/ivanizag/kaypro-disassembly/blob/master/chars/81-146a.bin) once, checks its SHA-256 and embeds it in kaypro.exe. For an offline build place 81-146a.bin in this directory first. To move the app, keep ntvcm.exe beside kaypro.exe or one directory above it.

Run from the directory containing your CP/M files. For example, from a Turbo Pascal 3 directory run

```bat
C:\github\ntvcm\kaypro\kaypro.exe -C -b TURBO.COM
```

Arguments pass through unchanged. Use ntvcm's `-v:k` for Kaypro II escape sequences or `-v:5` for VT52 when the program requires it. No terminal translation is forced. Help and version requests run in the calling terminal.

Press **F11** to fill the current monitor without a title bar or borders. The CRT keeps its 4:3 proportions. Press **F11** again to restore the previous window. The emulator does not receive F11.

The window closes when ntvcm exits and returns its exit code. Closing the window by hand terminates ntvcm immediately, so save changes and quit inside the guest when possible. For errors, `-p` reports and programs finishing in under half a second, the launcher copies the final screen to the calling terminal. This is limited to the last 24 rows. Use `-d` to keep ntvcm from clearing its screen on exit. Use `-f` for scripted input since the guest reads a private Windows console.

## Display

The native Windows host reads the private console and sends keyboard events to it. The portable C++ renderer uses the [Kaypro II raster layout](https://github.com/mamedev/mame/blob/master/src/mame/kaypro/kaypro_v.cpp) with 80 by 24 cells, seven dots per cell and ten scanlines per row. It models beam intensity, phosphor diffusion, curved glass and edge shading. The optics are an approximation. The original ROM supplies the ASCII glyphs. Block characters and common box corners produced by `-k` are drawn separately. Unsupported extended characters appear as question marks.

## Smoke test

Close any other Kaypro windows and run `pwsh -File kaypro\smoke.ps1` from the repo root. This runs a small CP/M program in a temporary directory, checks its argument, toggles fullscreen twice, sends a key and verifies the window closes with the guest's return code.
