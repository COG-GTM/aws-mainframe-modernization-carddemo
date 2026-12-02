      ******************************************************************
      * Reference-only (s4.5 golden set): PRTCATBL STEP10R is a DFSORT
      * step, which GnuCOBOL cannot run. This program re-does it from
      * app/jcl/PRTCATBL.jcl with a COBOL SORT, independently of the
      * Java job:
      *   SORT FIELDS=(TRANCAT-ACCT-ID,A,TRANCAT-TYPE-CD,A,TRANCAT-CD,A)
      *   OUTREC FIELDS=(TRANCAT-ACCT-ID,X,TRANCAT-TYPE-CD,X,
      *       TRANCAT-CD,X,TRAN-CAT-BAL,EDIT=(TTTTTTTTT.TT),9X)
      * The OUTREC is 41 bytes and SORTOUT is LRECL=40, so only 8 of
      * the 9 trailing blanks fit. EDIT without a sign digit drops the
      * sign of TRAN-CAT-BAL.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRTCATBL.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SORTIN-FILE ASSIGN TO SORTIN
                  ORGANIZATION IS LINE SEQUENTIAL.
           SELECT SORT-WORK ASSIGN TO SORTWK.
           SELECT SORTOUT-FILE ASSIGN TO SORTOUT
                  ORGANIZATION IS SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD  SORTIN-FILE.
       01  FD-SORTIN-REC               PIC X(50).
       SD  SORT-WORK.
       01  SORT-REC.
           05  TRANCAT-ACCT-ID         PIC 9(11).
           05  TRANCAT-TYPE-CD         PIC X(02).
           05  TRANCAT-CD              PIC 9(04).
           05  TRAN-CAT-BAL            PIC S9(09)V99.
           05  FILLER                  PIC X(22).
       FD  SORTOUT-FILE.
       01  FD-SORTOUT-REC.
           05  OUT-ACCT-ID             PIC X(11).
           05  FILLER                  PIC X(01).
           05  OUT-TYPE-CD             PIC X(02).
           05  FILLER                  PIC X(01).
           05  OUT-CAT-CD              PIC X(04).
           05  FILLER                  PIC X(01).
           05  OUT-CAT-BAL             PIC 9(09).99.
           05  FILLER                  PIC X(08).
       WORKING-STORAGE SECTION.
       01  WS-EOF                      PIC X(01) VALUE 'N'.
       01  WS-RECORD                   PIC X(50).
       PROCEDURE DIVISION.
           SORT SORT-WORK
               ON ASCENDING KEY TRANCAT-ACCT-ID TRANCAT-TYPE-CD
                                TRANCAT-CD
               WITH DUPLICATES IN ORDER
               USING SORTIN-FILE
               OUTPUT PROCEDURE IS 1000-OUTREC
           GOBACK.

       1000-OUTREC.
           OPEN OUTPUT SORTOUT-FILE
           PERFORM UNTIL WS-EOF = 'Y'
               RETURN SORT-WORK
                   AT END MOVE 'Y' TO WS-EOF
                   NOT AT END
                       MOVE SPACES TO FD-SORTOUT-REC
                       MOVE SORT-REC(1:11) TO OUT-ACCT-ID
                       MOVE TRANCAT-TYPE-CD TO OUT-TYPE-CD
                       MOVE SORT-REC(14:4) TO OUT-CAT-CD
                       MOVE TRAN-CAT-BAL TO OUT-CAT-BAL
                       WRITE FD-SORTOUT-REC
               END-RETURN
           END-PERFORM
           CLOSE SORTOUT-FILE.
