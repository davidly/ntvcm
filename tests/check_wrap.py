"""Run inside a private Windows console so the calling terminal stays untouched."""
import ctypes
import os
from pathlib import Path
import subprocess
import sys

kernel = ctypes.WinDLL('kernel32', use_last_error=True)
kernel.GetStdHandle.restype = ctypes.c_void_p
out = ctypes.c_void_p(kernel.GetStdHandle(-11))
inp = ctypes.c_void_p(kernel.GetStdHandle(-10))


def check(ok):
    if not ok:
        raise ctypes.WinError(ctypes.get_last_error())


def mode(handle):
    value = ctypes.c_ulong()
    check(kernel.GetConsoleMode(handle, ctypes.byref(value)))
    return value.value


# Start with processed output and wrapping, without virtual terminal processing.
check(kernel.SetConsoleMode(out, 3))
input_mode = mode(inp)
width = os.get_terminal_size().columns
# CP/M BDOS 9 prints the string at 0109h, then RET exits to CP/M.
message = b'A' * width + b'\r\nB\r\n'
Path('WRAP.COM').write_bytes(bytes.fromhex('11 09 01 0e 09 cd 05 00 c9') + message + b'$')
for flags in ([], ['-c']):
    check(kernel.SetConsoleCursorPosition(out, 1 << 16))  # column 0, row 1
    os.write(1, b'.')
    check(kernel.SetConsoleCursorPosition(out, 0))
    subprocess.run([sys.argv[1], *flags, 'WRAP.COM'], check=True, timeout=10)
    if mode(out) != 3 or mode(inp) != input_mode:
        sys.exit('Console modes changed on exit')
    screen = ctypes.create_unicode_buffer(width + 2)
    count = ctypes.c_ulong()
    check(kernel.ReadConsoleOutputCharacterW(out, screen, width + 1, 0, ctypes.byref(count)))
    if screen.value != 'A' * width + 'B':
        sys.exit('Expected B directly below the full row')
