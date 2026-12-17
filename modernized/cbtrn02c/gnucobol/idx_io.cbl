       IDENTIFICATION DIVISION.
       PROGRAM-ID. IDXIO.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FLAT50-IN ASSIGN TO FLATIN
                  ORGANIZATION IS SEQUENTIAL
                  ACCESS MODE IS SEQUENTIAL
                  FILE STATUS IS WS-FLAT-STAT.

           SELECT FLAT300-IN ASSIGN TO FLATIN
                  ORGANIZATION IS SEQUENTIAL
                  ACCESS MODE IS SEQUENTIAL
                  FILE STATUS IS WS-FLAT-STAT.

           SELECT FLAT50-OUT ASSIGN TO FLATOUT
                  ORGANIZATION IS SEQUENTIAL
                  ACCESS MODE IS SEQUENTIAL
                  FILE STATUS IS WS-FLAT-STAT.

           SELECT FLAT300-OUT ASSIGN TO FLATOUT
                  ORGANIZATION IS SEQUENTIAL
                  ACCESS MODE IS SEQUENTIAL
                  FILE STATUS IS WS-FLAT-STAT.

           SELECT FLAT350-OUT ASSIGN TO FLATOUT
                  ORGANIZATION IS SEQUENTIAL
                  ACCESS MODE IS SEQUENTIAL
                  FILE STATUS IS WS-FLAT-STAT.

           SELECT XREF-IDX ASSIGN TO IDXFILE
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS DYNAMIC
                  RECORD KEY IS XREF-KEY
                  FILE STATUS IS WS-IDX-STAT.

           SELECT ACCT-IDX ASSIGN TO IDXFILE
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS DYNAMIC
                  RECORD KEY IS ACCT-KEY
                  FILE STATUS IS WS-IDX-STAT.

           SELECT TCAT-IDX ASSIGN TO IDXFILE
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS DYNAMIC
                  RECORD KEY IS TCAT-KEY
                  FILE STATUS IS WS-IDX-STAT.

           SELECT TRAN-IDX ASSIGN TO IDXFILE
                  ORGANIZATION IS INDEXED
                  ACCESS MODE IS DYNAMIC
                  RECORD KEY IS TRAN-KEY
                  FILE STATUS IS WS-IDX-STAT.

       DATA DIVISION.
       FILE SECTION.
       FD  FLAT50-IN.
       01  FLAT50-IN-REC                PIC X(50).

       FD  FLAT300-IN.
       01  FLAT300-IN-REC               PIC X(300).

       FD  FLAT50-OUT.
       01  FLAT50-OUT-REC               PIC X(50).

       FD  FLAT300-OUT.
       01  FLAT300-OUT-REC              PIC X(300).

       FD  FLAT350-OUT.
       01  FLAT350-OUT-REC              PIC X(350).

       FD  XREF-IDX.
       01  XREF-IDX-REC.
           05 XREF-KEY                  PIC X(16).
           05 FILLER                    PIC X(34).

       FD  ACCT-IDX.
       01  ACCT-IDX-REC.
           05 ACCT-KEY                  PIC 9(11).
           05 FILLER                    PIC X(289).

       FD  TCAT-IDX.
       01  TCAT-IDX-REC.
           05 TCAT-KEY                  PIC X(17).
           05 FILLER                    PIC X(33).

       FD  TRAN-IDX.
       01  TRAN-IDX-REC.
           05 TRAN-KEY                  PIC X(16).
           05 FILLER                    PIC X(334).

       WORKING-STORAGE SECTION.
       01  WS-MODE                      PIC X(20).
       01  WS-FLAT-STAT                 PIC X(2).
       01  WS-IDX-STAT                  PIC X(2).
       01  WS-EOF                       PIC X(1) VALUE 'N'.

       PROCEDURE DIVISION.
           ACCEPT WS-MODE FROM COMMAND-LINE
           EVALUATE FUNCTION TRIM(WS-MODE)
               WHEN 'LOAD-XREF'
                   PERFORM DO-LOAD-XREF
               WHEN 'LOAD-ACCT'
                   PERFORM DO-LOAD-ACCT
               WHEN 'LOAD-TCATBAL'
                   PERFORM DO-LOAD-TCATBAL
               WHEN 'DUMP-TRAN'
                   PERFORM DO-DUMP-TRAN
               WHEN 'DUMP-ACCT'
                   PERFORM DO-DUMP-ACCT
               WHEN 'DUMP-TCATBAL'
                   PERFORM DO-DUMP-TCATBAL
               WHEN OTHER
                   DISPLAY 'UNKNOWN MODE: ' WS-MODE
                   MOVE 16 TO RETURN-CODE
           END-EVALUATE
           GOBACK.

       CHECK-FLAT-OK.
           IF WS-FLAT-STAT NOT = '00'
               DISPLAY 'FLAT IO ERROR: STATUS=' WS-FLAT-STAT
               MOVE 16 TO RETURN-CODE
               GOBACK
           END-IF.

       CHECK-IDX-OK.
           IF WS-IDX-STAT NOT = '00'
               DISPLAY 'IDX IO ERROR: STATUS=' WS-IDX-STAT
               MOVE 16 TO RETURN-CODE
               GOBACK
           END-IF.

       DO-LOAD-XREF.
           OPEN INPUT FLAT50-IN
           PERFORM CHECK-FLAT-OK
           OPEN OUTPUT XREF-IDX
           PERFORM CHECK-IDX-OK
           PERFORM UNTIL WS-EOF = 'Y'
               READ FLAT50-IN
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM CHECK-FLAT-OK
                       WRITE XREF-IDX-REC FROM FLAT50-IN-REC
                       PERFORM CHECK-IDX-OK
               END-READ
           END-PERFORM
           CLOSE FLAT50-IN XREF-IDX
           PERFORM CHECK-FLAT-OK
           PERFORM CHECK-IDX-OK.

       DO-LOAD-ACCT.
           OPEN INPUT FLAT300-IN
           PERFORM CHECK-FLAT-OK
           OPEN OUTPUT ACCT-IDX
           PERFORM CHECK-IDX-OK
           PERFORM UNTIL WS-EOF = 'Y'
               READ FLAT300-IN
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM CHECK-FLAT-OK
                       WRITE ACCT-IDX-REC FROM FLAT300-IN-REC
                       PERFORM CHECK-IDX-OK
               END-READ
           END-PERFORM
           CLOSE FLAT300-IN ACCT-IDX
           PERFORM CHECK-FLAT-OK
           PERFORM CHECK-IDX-OK.

       DO-LOAD-TCATBAL.
           OPEN INPUT FLAT50-IN
           PERFORM CHECK-FLAT-OK
           OPEN OUTPUT TCAT-IDX
           PERFORM CHECK-IDX-OK
           PERFORM UNTIL WS-EOF = 'Y'
               READ FLAT50-IN
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM CHECK-FLAT-OK
                       WRITE TCAT-IDX-REC FROM FLAT50-IN-REC
                       PERFORM CHECK-IDX-OK
               END-READ
           END-PERFORM
           CLOSE FLAT50-IN TCAT-IDX
           PERFORM CHECK-FLAT-OK
           PERFORM CHECK-IDX-OK.

       DO-DUMP-TRAN.
           OPEN INPUT TRAN-IDX
           PERFORM CHECK-IDX-OK
           OPEN OUTPUT FLAT350-OUT
           PERFORM CHECK-FLAT-OK
           PERFORM UNTIL WS-EOF = 'Y'
               READ TRAN-IDX NEXT
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM CHECK-IDX-OK
                       WRITE FLAT350-OUT-REC FROM TRAN-IDX-REC
                       PERFORM CHECK-FLAT-OK
               END-READ
           END-PERFORM
           CLOSE TRAN-IDX FLAT350-OUT
           PERFORM CHECK-IDX-OK
           PERFORM CHECK-FLAT-OK.

       DO-DUMP-ACCT.
           OPEN INPUT ACCT-IDX
           PERFORM CHECK-IDX-OK
           OPEN OUTPUT FLAT300-OUT
           PERFORM CHECK-FLAT-OK
           PERFORM UNTIL WS-EOF = 'Y'
               READ ACCT-IDX NEXT
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM CHECK-IDX-OK
                       WRITE FLAT300-OUT-REC FROM ACCT-IDX-REC
                       PERFORM CHECK-FLAT-OK
               END-READ
           END-PERFORM
           CLOSE ACCT-IDX FLAT300-OUT
           PERFORM CHECK-IDX-OK
           PERFORM CHECK-FLAT-OK.

       DO-DUMP-TCATBAL.
           OPEN INPUT TCAT-IDX
           PERFORM CHECK-IDX-OK
           OPEN OUTPUT FLAT50-OUT
           PERFORM CHECK-FLAT-OK
           PERFORM UNTIL WS-EOF = 'Y'
               READ TCAT-IDX NEXT
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       PERFORM CHECK-IDX-OK
                       WRITE FLAT50-OUT-REC FROM TCAT-IDX-REC
                       PERFORM CHECK-FLAT-OK
               END-READ
           END-PERFORM
           CLOSE TCAT-IDX FLAT50-OUT
           PERFORM CHECK-IDX-OK
           PERFORM CHECK-FLAT-OK.
