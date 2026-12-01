      * Test double for the CICS services a stubbed program uses.
      * Shared with the driver through EXTERNAL storage.
       01  HX-EIB EXTERNAL.
           05  EIBCALEN                    PIC S9(4) COMP.
           05  EIBAID                      PIC X.
       01  HX-AREA EXTERNAL.
           05  HX-MAP-IN                   PIC X(1000).
           05  HX-MAP-OUT                  PIC X(1000).
           05  HX-COMMAREA                 PIC X(2000).
           05  HX-CARD-REC                 PIC X(150).
           05  HX-REWRITE-COUNT            PIC 9(4).
           05  HX-LAST-CMD                 PIC X(8).
           05  HX-XCTL-PGM                 PIC X(8).
