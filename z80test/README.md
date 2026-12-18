# Z80 instruction exercisers

`zexdoc.com` and `zexall.com` are Frank D. Cringle's Z80 instruction set
exercisers, distributed with his YAZE (Yet Another Z80 Emulator). Each runs 67
groups of instructions over many operand and flag combinations and compares a
CRC of the results with one recorded on a real Z80. `zexdoc` checks only the
documented flags; `zexall` also checks the undocumented Y and X flags (bits 5
and 3).

    ntvcm zexdoc.com
    ntvcm zexall.com

Each prints `OK` for every group and ends with `Tests complete`, in about ten
seconds on a current PC. `python3 tests/smoke.py -k cpu` runs both.

Sources:

* [agn453/ZEXALL](https://github.com/agn453/ZEXALL): the source, updated to
  assemble with ZSM4, and the original binaries (GPL v2).
* [begoon/z80exer](https://github.com/begoon/z80exer): the source as supplied
  with YAZE, modified by J.G. Harston to assemble with ZMAC and MAXAM.
* [YAZE-AG](https://www.mathematik.uni-ulm.de/users/ag/yaze-ag/), Andreas
  Gerlich's continuation of YAZE, which still ships both programs.

[z80test-cpm](../z80test-cpm/README.md) is a different, newer Z80 test suite
built from source.
