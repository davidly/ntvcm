# CPU tests

The CP/M programs here test the 8080 and Z80 emulation. Run them with
`tests/ra.sh` (Windows: `tests\ra.bat`); `python3 tests/smoke.py` runs all of
them but 8080EXER and compares their output with `tests/smoke_baseline/`.

| Program | Mode | What it is |
| --- | --- | --- |
| `TST8080.COM`, `TEST.COM` | 8080 (`-8`) | Microcosm Associates 8080/8085 CPU Diagnostic version 1.0 (1980), often called the Kelly Smith test. Prints `CPU IS OPERATIONAL`. |
| `8080PRE.COM` | 8080 | Ian Bartholomew and Frank Cringle's preliminary test, which checks jumps, calls and loads before the exerciser runs. |
| `8080EX1.COM` | 8080 | Ian Bartholomew's 8080/8085 instruction exerciser, adapted from Frank Cringle's Z80 exerciser, with the CRCs of a real 8080. Prints `OK` for each of 25 groups. |
| `8080EXER.COM` | 8080 | The same exerciser as distributed, with every expected CRC zero: it reports `ERROR` for each group and prints the CRCs to compare with real silicon. It cannot pass; use 8080EX1. |
| `CPUTEST.COM` | 8080 and Z80 | SuperSoft Associates Diagnostics II V1.2 CPU test (1981). Detects the CPU, then tests its instructions; prints `CPU TESTS OK`. |

The Z80 exercisers, zexdoc and zexall, are in [z80test](../z80test/README.md).

Sources:

* 8080 exerciser documentation, covering 8080PRE and 8080EXER:
  [8080/8085 CPU Exerciser](https://altairclone.com/downloads/cpu_tests/8080_8085%20CPU%20Exerciser.pdf)
* 8080EX1 source, ported to a portable assembler:
  [begoon/8080ex1](https://github.com/begoon/8080ex1); PCjs runs it in the
  browser at [pcjs.org](https://www.pcjs.org/machines/pcx80/exerciser/).
* SuperSoft Diagnostics II:
  [CPU.HLP](https://discmaster.textfiles.com/view/7022/CPM_CDROM.iso/mbug/mbug001.arc/CPU.HLP)
  from a CP/M archive.
* The Microcosm Associates diagnostic circulates in CP/M software archives;
  no original distribution was found.

The Python checks here need no other tools: `cyclecheck.py` (Z80 cycle counts),
`flagcheck.py` (SBC HL flags) and `aluflagcheck.py` (exhaustive 8080 and Z80
ALU flags). [timing](timing/README.md) has cycle-count regression programs.
