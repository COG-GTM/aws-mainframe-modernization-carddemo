# Business rules baseline

Plan step s1.3. One file per in-scope COBOL program (31, `d-scope`), plus one per procedure copybook. Each file has the curated business
rules at paragraph level, then the generated source facts. Ports in phases 4-5 are built and tested
against these files. Facts cite source lines; interpretations are marked **Assumption**.

Spec errors found after this baseline merged are fixed by the port tickets (s4.x/s5.x). Each port
must check every rule it implements against the cited source and correct this file when they differ.

Regenerate the source facts and this index with `python3 scripts/business_rules/build_rules.py`;
CI runs it with `--check` (stale facts, missing paragraphs, broken citations and unknown messages fail).

Citation format: `Lnnn` or `Lnnn-mmm` is a line range of the program's own source file;
`app/<dir>/<file>:nnn` is a line of another file (copybook, BMS map, JCL).

| Program | Kind | Source | Lines | Paragraphs | Messages | File I/O | Arithmetic | Rules |
|---|---|---|---|---|---|---|---|---|
| [CBACT01C](CBACT01C.md) | batch | `app/cbl/CBACT01C.cbl` | 430 | 17 | 30 | 10 | 3 | curated |
| [CBACT02C](CBACT02C.md) | batch | `app/cbl/CBACT02C.cbl` | 178 | 6 | 9 | 3 | 3 | curated |
| [CBACT03C](CBACT03C.md) | batch | `app/cbl/CBACT03C.cbl` | 178 | 6 | 10 | 3 | 3 | curated |
| [CBACT04C](CBACT04C.md) | batch | `app/cbl/CBACT04C.cbl` | 652 | 23 | 27 | 17 | 5 | curated |
| [CBCUS01C](CBCUS01C.md) | batch | `app/cbl/CBCUS01C.cbl` | 178 | 6 | 10 | 3 | 3 | curated |
| [CBEXPORT](CBEXPORT.md) | batch | `app/cbl/CBEXPORT.cbl` | 582 | 21 | 37 | 22 | 15 | curated |
| [CBIMPORT](CBIMPORT.md) | batch | `app/cbl/CBIMPORT.cbl` | 487 | 16 | 31 | 21 | 8 | curated |
| [CBSTM03A](CBSTM03A.md) | batch | `app/cbl/CBSTM03A.CBL` | 924 | 26 | 33 | 99 | 7 | curated |
| [CBSTM03B](CBSTM03B.md) | subprogram | `app/cbl/CBSTM03B.CBL` | 230 | 14 | 0 | 12 | 0 | curated |
| [CBTRN01C](CBTRN01C.md) | batch | `app/cbl/CBTRN01C.cbl` | 494 | 18 | 28 | 15 | 6 | curated |
| [CBTRN02C](CBTRN02C.md) | batch | `app/cbl/CBTRN02C.cbl` | 731 | 27 | 31 | 21 | 8 | curated |
| [CBTRN03C](CBTRN03C.md) | batch | `app/cbl/CBTRN03C.cbl` | 649 | 27 | 27 | 18 | 18 | curated |
| [COACTUPC](COACTUPC.md) | online (CICS) | `app/cbl/COACTUPC.cbl` | 4236 | 85 | 78 | 7 | 5 | curated |
| [COACTVWC](COACTVWC.md) | online (CICS) | `app/cbl/COACTVWC.cbl` | 941 | 35 | 31 | 3 | 0 | curated |
| [COADM01C](COADM01C.md) | online (CICS) | `app/cbl/COADM01C.cbl` | 288 | 8 | 7 | 0 | 0 | curated |
| [COBIL00C](COBIL00C.md) | online (CICS) | `app/cbl/COBIL00C.cbl` | 572 | 16 | 25 | 7 | 2 | curated |
| [COBSWAIT](COBSWAIT.md) | batch | `app/cbl/COBSWAIT.cbl` | 41 | 1 | 0 | 0 | 0 | curated |
| [COCRDLIC](COCRDLIC.md) | online (CICS) | `app/cbl/COCRDLIC.cbl` | 1459 | 39 | 17 | 8 | 7 | curated |
| [COCRDSLC](COCRDSLC.md) | online (CICS) | `app/cbl/COCRDSLC.cbl` | 887 | 34 | 20 | 2 | 0 | curated |
| [COCRDUPC](COCRDUPC.md) | online (CICS) | `app/cbl/COCRDUPC.cbl` | 1560 | 45 | 32 | 3 | 0 | curated |
| [COMEN01C](COMEN01C.md) | online (CICS) | `app/cbl/COMEN01C.cbl` | 308 | 7 | 8 | 0 | 0 | curated |
| [CORPT00C](CORPT00C.md) | online (CICS) | `app/cbl/CORPT00C.cbl` | 649 | 10 | 24 | 0 | 9 | curated |
| [COSGN00C](COSGN00C.md) | online (CICS) | `app/cbl/COSGN00C.cbl` | 260 | 6 | 7 | 1 | 0 | curated |
| [COTRN00C](COTRN00C.md) | online (CICS) | `app/cbl/COTRN00C.cbl` | 699 | 16 | 15 | 4 | 5 | curated |
| [COTRN01C](COTRN01C.md) | online (CICS) | `app/cbl/COTRN01C.cbl` | 330 | 9 | 6 | 1 | 0 | curated |
| [COTRN02C](COTRN02C.md) | online (CICS) | `app/cbl/COTRN02C.cbl` | 783 | 18 | 42 | 6 | 5 | curated |
| [COUSR00C](COUSR00C.md) | online (CICS) | `app/cbl/COUSR00C.cbl` | 695 | 16 | 14 | 4 | 5 | curated |
| [COUSR01C](COUSR01C.md) | online (CICS) | `app/cbl/COUSR01C.cbl` | 299 | 9 | 11 | 1 | 0 | curated |
| [COUSR02C](COUSR02C.md) | online (CICS) | `app/cbl/COUSR02C.cbl` | 414 | 11 | 18 | 2 | 0 | curated |
| [COUSR03C](COUSR03C.md) | online (CICS) | `app/cbl/COUSR03C.cbl` | 359 | 11 | 13 | 2 | 0 | curated |
| [CSUTLDTC](CSUTLDTC.md) | subprogram | `app/cbl/CSUTLDTC.cbl` | 157 | 3 | 0 | 0 | 0 | curated |

Procedure copybooks (paragraphs COPYed into programs; each including program links its file):

| Copybook | Source | Lines | Paragraphs | Included by | Rules |
|---|---|---|---|---|---|
| [CSSTRPFY](CSSTRPFY.md) | `app/cpy/CSSTRPFY.cpy` | 85 | 2 | COACTUPC, COACTVWC, COCRDLIC, COCRDSLC, COCRDUPC | curated |
| [CSUTLDPY](CSUTLDPY.md) | `app/cpy/CSUTLDPY.cpy` | 375 | 14 | COACTUPC | curated |
