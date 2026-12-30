"""Quick smoke test for ntvcm. Assumes ntvcm has been built in the repo root.

    python3 tests/smoke.py            # run everything (well under a minute)
    python3 tests/smoke.py -k cpu     # only checks whose name contains cpu
    python3 tests/smoke.py --update   # rewrite the baselines after an intended change

Checks (they run at the same time; results print in this order):
  cpu       8080 and Z80 exercisers (tests/README.md, z80test/README.md): TST8080, 8080PRE, TEST,
            CPUTEST in both modes, 8080EX1, zexdoc and zexall, output compared to baselines
  console   delayed wrapping at the right margin in a private Windows console
  timing    Z80 cycle counts: tests/cyclecheck.py and the tests/timing programs
  flags     tests/flagcheck.py and tests/aluflagcheck.py (exhaustive 8080 and Z80 ALU flags)
  disasm    the 8080 and Z80 disassembler against a golden listing, when a C++ compiler is available
  plm80     plm80/test.py: compile the PL/M-80 examples with Intel's compiler and run them
  mac80     mac80/test.py: assemble the MAC80 examples and run them
  int80     the quick int80/test.py tests: INTERP/80 against ntvcm
            plm80, mac80 and int80 need the native PDP-10 runner: plm80/pdp10.exe is included for
            Windows; on Linux and MacOS build it with plm80/m.sh. They are skipped without it.

More thorough: all of int80/test.py, plm80/dos/test.py, and the cpm_compilers repo.
"""
import argparse
import concurrent.futures
import gzip
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
TESTS = ROOT / 'tests'
BASE = TESTS / 'smoke_baseline'
EXE = 'ntvcm.exe' if os.name == 'nt' else 'ntvcm'
EMU = Path(os.environ.get('NTVCM', ROOT / EXE)).resolve()
# The native PDP-10 runner that plm80, mac80 and int80 run Intel's tools on. It is a local build.
PDP10 = ROOT / 'plm80' / ('pdp10.exe' if os.name == 'nt' else 'pdp10')


class Failure(Exception):
    pass


def ntvcm(args, cwd, timeout=120):
    r = subprocess.run([str(EMU), '-c', *args], cwd=cwd, stdin=subprocess.DEVNULL,
                       stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=timeout)
    return r.returncode, r.stdout.decode('latin-1').replace('\r\n', '\n')


def stable(text):
    # CPUTEST prints NULs and BELs; leave them out so the baselines read and diff as plain text.
    text = re.sub(r'[\x00-\x08\x0b-\x1f\x7f]', '', text)
    return '\n'.join(line.rstrip() for line in text.split('\n')).strip() + '\n'


def baseline(name, text, update):
    path = BASE / (name + '.txt')
    if update or not path.exists():
        BASE.mkdir(exist_ok=True)
        with open(path, 'w', encoding='latin-1', newline='\n') as f:
            f.write(text)
        return 'baseline written'
    with open(path, encoding='latin-1', newline='') as f:
        want = f.read()
    if want != text:
        w, g = want.split('\n'), text.split('\n')
        for i, (a, b) in enumerate(zip(w + [''] * len(g), g + [''] * len(w))):
            if a != b:
                raise Failure('%s differs from %s at line %d:\n      want: %r\n      got:  %r' %
                              (name, path.relative_to(ROOT), i + 1, a, b))
    return None


def python_check(args, cwd=ROOT, timeout=600):
    r = subprocess.run([sys.executable, *args], cwd=cwd, stdin=subprocess.DEVNULL, stdout=subprocess.PIPE,
                       stderr=subprocess.STDOUT, timeout=timeout, env=dict(os.environ, NTVCM=str(EMU)))
    out = r.stdout.decode(errors='replace').replace('\r\n', '\n')
    if r.returncode != 0:
        raise Failure('%s failed:\n%s' % (' '.join(str(a) for a in args), out[-1500:]))
    return out


def unittest_summary(out):
    ran = re.search(r'Ran (\d+) tests?', out)
    skipped = re.search(r'skipped=(\d+)', out)
    text = '%s unit tests' % (ran.group(1) if ran else '?')
    if skipped:
        reasons = sorted(set(re.findall(r"skipped '([^']*)'", out)))
        text += ' (%s skipped: %s)' % (skipped.group(1), '; '.join(reasons) or 'see the test output')
    return text


# ---------------------------------------------------------------- checks

# (program, run in 8080 mode, line that must appear). zexdoc and zexall take about ten seconds each and
# 8080EX1 a few; the rest are instant. 8080EXER is left out: its expected CRCs are all zero (tests/README.md).
CPU_PROGRAMS = [
    ('tests/TST8080.COM', True, 'CPU IS OPERATIONAL'),
    ('tests/8080PRE.COM', True, '8080 Preliminary tests complete'),
    ('tests/TEST.COM', True, 'CPU IS OPERATIONAL'),
    ('tests/CPUTEST.COM', True, 'CPU TESTS OK'),
    ('tests/CPUTEST.COM', False, 'CPU TESTS OK'),
    ('tests/8080EX1.COM', True, 'Tests complete'),
    ('z80test/zexdoc.com', False, 'Tests complete'),
    ('z80test/zexall.com', False, 'Tests complete'),
]


def check_cpu(update, work):
    def run(item):
        path, i8080, expect = item
        program = Path(path).name
        folder = work / ('%s_%s' % (Path(program).stem, '8080' if i8080 else 'z80'))
        folder.mkdir()
        shutil.copy(ROOT / path, folder / program)
        # zexall and zexdoc run all CPU programs in parallel and take over 2 minutes on a Raspberry Pi 4.
        rc, out = ntvcm((['-8'] if i8080 else []) + [program], folder, timeout=600)
        return item, folder.name, rc, out

    notes = []
    with concurrent.futures.ThreadPoolExecutor(max_workers=len(CPU_PROGRAMS)) as pool:
        for (program, i8080, expect), name, rc, out in pool.map(run, CPU_PROGRAMS):
            if rc != 0:
                raise Failure('%s exited with %d:\n%s' % (name, rc, out[-800:]))
            if expect not in out or 'ERROR' in out:
                errors = [line for line in out.split('\n') if 'ERROR' in line]
                raise Failure('%s did not print %r without errors:\n%s' % (name, expect, '\n'.join(errors[:5]) or out[-800:]))
            n = baseline('cpu_' + name.lower(), stable(out), update)
            if n:
                notes.append(name + ': ' + n)
    return '%d programs' % len(CPU_PROGRAMS) + ('; ' + '; '.join(notes) if notes else '')


# tests/timing programs and their Z80 cycle counts; tests/timing/README.md explains them.
TIMING = [('djnz_loop.com', 3364), ('jp_cc_taken.com', 3625), ('jp_cc_not_taken.com', 6948)]


def check_timing(update, work):
    out = python_check(['tests/cyclecheck.py', str(EMU)])
    count = len(re.findall(r'\sok$', out, re.M))
    for program, want in TIMING:
        shutil.copy(TESTS / 'timing' / program, work / program)
        rc, text = ntvcm(['-p', program], work)
        m = re.search(r'cycles:\s*([\d,]+)', text)
        got = int(m.group(1).replace(',', '')) if m else None
        if rc != 0 or got != want:
            raise Failure('tests/timing/%s: expected %d cycles, got %s (exit %d):\n%s' %
                          (program, want, got, rc, text[-500:]))
    return 'cyclecheck.py%s; %d timing programs' % (' (%d instructions)' % count if count else '', len(TIMING))


def check_flags(update, work):
    python_check(['tests/flagcheck.py', str(EMU)])
    out = python_check(['tests/aluflagcheck.py', str(EMU)])
    count = len(re.findall(r'^ok\s', out, re.M))
    return 'flagcheck.py; aluflagcheck.py (%d instructions)' % count


DISASM_HARNESS = r'''
#include "x80.cxx"
#include <stdio.h>
CDJLTrace tracer;
void x80_invoke_out( uint8_t ) {}
void x80_invoke_in( uint8_t ) {}
void x80_invoke_halt( void ) {}
uint8_t x80_invoke_hook( void ) { return 0; }
void x80_hard_exit( const char *, uint8_t, uint8_t ) { exit( 1 ); }
const char * emulator_symbol_lookup( uint16_t, uint16_t & o ) { o = 0; return ""; }

static void show( const char * mode, const uint8_t * code, int n )
{
    memcpy( memory + 0x100, code, n );
    memcpy( memory + 0x100 + n, "\x34\x12\x78\x56\x00\x00", 6 );
    const char * p = x80_render_operation( 0x100 );
    int len = x80_instruction_length( 0x100 );
    printf( "%s", mode );
    for ( int i = 0; i < n; i++ )
        printf( " %02x", code[ i ] );
    printf( " %d %s\n", len, p );
}

int main()
{
    uint8_t c[ 4 ];
    reg.fZ80Mode = false;
    for ( int op = 0; op < 256; op++ ) { c[ 0 ] = (uint8_t) op; show( "8080", c, 1 ); }
    reg.fZ80Mode = true;
    for ( int op = 0; op < 256; op++ ) { c[ 0 ] = (uint8_t) op; show( "z80", c, 1 ); }
    const uint8_t prefixes[] = { 0xcb, 0xed, 0xdd, 0xfd };
    for ( uint8_t pre : prefixes )
        for ( int op = 0; op < 256; op++ ) { c[ 0 ] = pre; c[ 1 ] = (uint8_t) op; show( "z80", c, 2 ); }
    const uint8_t index_prefixes[] = { 0xdd, 0xfd };
    for ( uint8_t pre : index_prefixes )
        for ( int op = 0; op < 256; op++ ) { c[ 0 ] = pre; c[ 1 ] = 0xcb; c[ 2 ] = 0x05; c[ 3 ] = (uint8_t) op; show( "z80", c, 4 ); }
    return 0;
}
'''


def check_disasm(update, work):
    cxx = os.environ.get('CXX') or shutil.which('c++') or shutil.which('g++') or shutil.which('clang++')
    if not cxx:
        return 'SKIP: no C++ compiler'
    (work / 'dis.cxx').write_text(DISASM_HARNESS)
    exe = work / 'dis'
    r = subprocess.run([cxx, '-std=c++17', '-O1', '-I', str(ROOT), str(work / 'dis.cxx'), '-o', str(exe)],
                       stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
    if r.returncode != 0:
        raise Failure('disassembler harness did not compile:\n' + r.stdout.decode(errors='replace')[-1500:])
    # The Windows C runtime writes \r\n in text mode; the baseline uses \n.
    text = subprocess.run([str(exe)], stdout=subprocess.PIPE, check=True).stdout.decode().replace('\r\n', '\n')
    lines = text.count('\n')
    path = BASE / 'disasm.txt.gz'
    if update or not path.exists():
        BASE.mkdir(exist_ok=True)
        with gzip.open(path, 'wt', newline='\n') as f:
            f.write(text)
        return '%d encodings; baseline written' % lines
    with gzip.open(path, 'rt') as f:
        want = f.read()
    if want != text:
        diffs = [(a, b) for a, b in zip(want.split('\n'), text.split('\n')) if a != b]
        first = diffs[0] if diffs else ('%d lines' % want.count('\n'), '%d lines' % lines)
        raise Failure('%d encodings disassemble differently, e.g.\n      want: %s\n      got:  %s' %
                      (len(diffs), first[0], first[1]))
    return '%d encodings' % lines


def native_runner_hint():
    # The native runner can be older than pdp10.cxx after a pull.
    if PDP10.exists() and PDP10.stat().st_mtime < (ROOT / 'plm80' / 'pdp10.cxx').stat().st_mtime:
        return '\n      (plm80/%s is older than pdp10.cxx: rebuild it with plm80/m.sh or plm80\\m.bat)' % PDP10.name
    return ''


def tool_check(args, cwd=ROOT):
    # Without the native runner these tests fall back to a Python PDP-10 that takes minutes.
    if not PDP10.exists():
        return 'SKIP: plm80/%s not built (plm80/m.sh or plm80\\m.bat)' % PDP10.name
    try:
        out = python_check(args, cwd)
    except Failure as e:
        raise Failure(str(e) + native_runner_hint())
    return unittest_summary(out)


def check_plm80(update, work):
    return tool_check(['plm80/test.py'])


def check_mac80(update, work):
    return tool_check(['mac80/test.py'])


# The rest of int80/test.py takes about two minutes: test_plm80_examples, test_supersoft_cputest, test_flags.
INT80_QUICK = ['test.INT80.test_cpu_diagnostics', 'test.INT80.test_memory_sizes', 'test.INT80.test_exits_and_errors',
               'test.Assembled.test_tape_example', 'test.Assembled.test_mac80_examples',
               'test.Assembled.test_instruction_timing']


def check_int80(update, work):
    return tool_check(['-m', 'unittest', *INT80_QUICK], cwd=ROOT / 'int80')


def check_console(update, work):
    if os.name != 'nt':
        return 'SKIP: Windows console only'
    startup = subprocess.STARTUPINFO()
    startup.dwFlags |= subprocess.STARTF_USESHOWWINDOW
    startup.wShowWindow = 0
    result = subprocess.run([sys.executable, str(TESTS / 'check_wrap.py'), str(EMU)],
                            cwd=work, creationflags=subprocess.CREATE_NEW_CONSOLE,
                            startupinfo=startup, timeout=30)
    if result.returncode:
        raise Failure('Windows console wrap or mode restoration failed')
    return 'right margin and console mode restoration'


CHECKS = [('cpu', check_cpu), ('console', check_console), ('timing', check_timing), ('flags', check_flags), ('disasm', check_disasm),
          ('plm80', check_plm80), ('mac80', check_mac80), ('int80', check_int80)]


def main():
    ap = argparse.ArgumentParser(description=__doc__.split('\n')[0])
    ap.add_argument('-k', action='append', default=[], help='run only checks whose name contains this')
    ap.add_argument('--update', action='store_true', help='rewrite baselines')
    args = ap.parse_args()

    if not EMU.exists():
        sys.exit('ntvcm not found at %s: build it first (m.sh or m.bat), or set NTVCM' % EMU)

    checks = [(name, fn) for name, fn in CHECKS if not args.k or any(k in name for k in args.k)]
    failed = 0
    start = time.time()
    with tempfile.TemporaryDirectory() as tmp:
        def run(item):
            name, fn = item
            t = time.time()
            work = Path(tmp) / name
            work.mkdir()
            try:
                detail = fn(args.update, work)
                status = 'SKIP' if detail.startswith('SKIP') else 'PASS'
                return '%s  %-7s %5.1fs  %s' % (status, name, time.time() - t, detail.replace('SKIP: ', '')), False
            except (Failure, subprocess.TimeoutExpired, OSError) as e:
                return 'FAIL  %-7s %5.1fs  %s' % (name, time.time() - t, e), True

        # The checks are independent, so run them at once and print each result in order as it is ready.
        with concurrent.futures.ThreadPoolExecutor(max_workers=len(checks) or 1) as pool:
            for line, bad in pool.map(run, checks):
                failed += bad
                print(line)
                sys.stdout.flush()
    print('%s in %.1fs' % ('FAILED: %d check(s)' % failed if failed else 'all passed', time.time() - start))
    sys.exit(1 if failed else 0)


if __name__ == '__main__':
    main()
