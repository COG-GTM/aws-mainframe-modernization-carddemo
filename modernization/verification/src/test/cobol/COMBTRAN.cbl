      ******************************************************************
      * Golden-set reference for the JCL member COMBTRAN, which has no
      * COBOL source: STEP05R DFSORT SORT FIELDS=(TRAN-ID,A) of SORTIN
      * (TRANSACT.BKUP(0)) and SORTIN2 (SYSTRAN(0)) into SORTOUT
      * (TRANSACT.COMBINED(+1)), then STEP10 IDCAMS REPRO of the combined
      * file into the TRANSACT KSDS (TRANFILE). A duplicate key is not
      * loaded and ends the job with RC 8, as REPRO does.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COMBTRAN.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BKUP-FILE ASSIGN TO SORTIN
               ORGANIZATION IS INDEXED ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS BKUP-ID FILE STATUS IS WS-STATUS.
           SELECT SYS-FILE ASSIGN TO SORTIN2
               ORGANIZATION IS INDEXED ACCESS MODE IS SEQUENTIAL
               RECORD KEY IS SYS-ID FILE STATUS IS WS-STATUS.
           SELECT SORT-WORK ASSIGN TO SORTWK1.
           SELECT COMB-FILE ASSIGN TO SORTOUT
               ORGANIZATION IS SEQUENTIAL FILE STATUS IS WS-STATUS.
           SELECT TRAN-FILE ASSIGN TO TRANFILE
               ORGANIZATION IS INDEXED ACCESS MODE IS RANDOM
               RECORD KEY IS TRAN-ID FILE STATUS IS WS-STATUS.
       DATA DIVISION.
       FILE SECTION.
       FD  BKUP-FILE.
       01  BKUP-RECORD.
           05  BKUP-ID                 PIC X(16).
           05  FILLER                  PIC X(334).
       FD  SYS-FILE.
       01  SYS-RECORD.
           05  SYS-ID                  PIC X(16).
           05  FILLER                  PIC X(334).
       SD  SORT-WORK.
       01  SORT-RECORD.
           05  SORT-ID                 PIC X(16).
           05  FILLER                  PIC X(334).
       FD  COMB-FILE.
       01  COMB-RECORD                 PIC X(350).
       FD  TRAN-FILE.
       01  TRAN-RECORD.
           05  TRAN-ID                 PIC X(16).
           05  FILLER                  PIC X(334).
       WORKING-STORAGE SECTION.
       01  WS-STATUS                   PIC XX.
       01  WS-EOF                      PIC X VALUE 'N'.
       01  WS-RC                       PIC 9(4) VALUE 0.
       PROCEDURE DIVISION.
       STEP05R.
           SORT SORT-WORK ON ASCENDING KEY SORT-ID
               USING BKUP-FILE SYS-FILE
               GIVING COMB-FILE.
       STEP10.
           OPEN INPUT COMB-FILE
           OPEN I-O TRAN-FILE
           PERFORM UNTIL WS-EOF = 'Y'
               READ COMB-FILE
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       MOVE COMB-RECORD TO TRAN-RECORD
                       WRITE TRAN-RECORD
                           INVALID KEY MOVE 8 TO WS-RC
                       END-WRITE
               END-READ
           END-PERFORM
           CLOSE COMB-FILE TRAN-FILE
           MOVE WS-RC TO RETURN-CODE
           STOP RUN.
