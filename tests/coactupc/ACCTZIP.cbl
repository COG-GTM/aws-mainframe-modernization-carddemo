       IDENTIFICATION DIVISION.
       PROGRAM-ID. ACCTZIP.
      * Runs COACTUPC 9600-WRITE-PROCESSING account-prep code against
      * the CVACT01Y layout and shows what the REWRITE puts on ACCTDAT.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-UPD.
           COPY UPDREC.
       01  WS-NEW.
           COPY NEWACCT.
       COPY CVACT01Y.
       01  WS-ORIG-ZIP                PIC X(10).
       01  WS-ORIG-GRP                PIC X(10).
       01  WS-LEN-UPD                 PIC 9(4).
       01  WS-LEN-ACC                 PIC 9(4).
       PROCEDURE DIVISION.
      * 1. EXEC CICS READ UPDATE INTO(ACCOUNT-RECORD): stored record
           MOVE SPACES                 TO ACCOUNT-RECORD
           MOVE 00000000011            TO ACCT-ID
           MOVE 'Y'                    TO ACCT-ACTIVE-STATUS
           MOVE 1500.25                TO ACCT-CURR-BAL
           MOVE 9000                   TO ACCT-CREDIT-LIMIT
           MOVE 2000                   TO ACCT-CASH-CREDIT-LIMIT
           MOVE '2014-11-20'           TO ACCT-OPEN-DATE
           MOVE '2025-05-20'           TO ACCT-EXPIRAION-DATE
           MOVE '2024-05-20'           TO ACCT-REISSUE-DATE
           MOVE 0                      TO ACCT-CURR-CYC-CREDIT
           MOVE 0                      TO ACCT-CURR-CYC-DEBIT
           MOVE '98101-1234'           TO ACCT-ADDR-ZIP
           MOVE 'GOLD000001'           TO ACCT-GROUP-ID
           MOVE ACCT-ADDR-ZIP          TO WS-ORIG-ZIP
      * 2. User saves the screen, changing only the group id
           MOVE ACCT-ID                TO ACUP-NEW-ACCT-ID
           MOVE ACCT-ACTIVE-STATUS     TO ACUP-NEW-ACTIVE-STATUS
           MOVE ACCT-CURR-BAL          TO ACUP-NEW-CURR-BAL-N
           MOVE ACCT-CREDIT-LIMIT      TO ACUP-NEW-CREDIT-LIMIT-N
           MOVE ACCT-CASH-CREDIT-LIMIT TO ACUP-NEW-CASH-CREDIT-LIMIT-N
           MOVE '20141120'             TO ACUP-NEW-OPEN-DATE
           MOVE '20250520'             TO ACUP-NEW-EXPIRAION-DATE
           MOVE '20240520'             TO ACUP-NEW-REISSUE-DATE
           MOVE 0                      TO ACUP-NEW-CURR-CYC-CREDIT-N
           MOVE 0                      TO ACUP-NEW-CURR-CYC-DEBIT-N
           MOVE 'PLAT000002'           TO ACUP-NEW-GROUP-ID
      * 3. COACTUPC's own prep code, extracted verbatim
           COPY PREP.
      * 4. EXEC CICS REWRITE FROM(ACCT-UPDATE-RECORD)
      *    LENGTH(LENGTH OF ACCT-UPDATE-RECORD)
           MOVE LENGTH OF ACCT-UPDATE-RECORD TO WS-LEN-UPD
           MOVE LENGTH OF ACCOUNT-RECORD     TO WS-LEN-ACC
           MOVE ACCT-UPDATE-RECORD     TO ACCOUNT-RECORD
           DISPLAY 'record length   update=' WS-LEN-UPD
                   ' ACCTDAT=' WS-LEN-ACC
           DISPLAY 'ACCT-ADDR-ZIP   before=[' WS-ORIG-ZIP
                   '] after=[' ACCT-ADDR-ZIP ']'
           DISPLAY 'ACCT-GROUP-ID   wanted=[PLAT000002] after=['
                   ACCT-GROUP-ID ']'
           IF WS-LEN-UPD = WS-LEN-ACC
              AND ACCT-ADDR-ZIP = WS-ORIG-ZIP
              AND ACCT-GROUP-ID = 'PLAT000002'
              DISPLAY 'RESULT: PASS'
           ELSE
              DISPLAY 'RESULT: FAIL'
              MOVE 1 TO RETURN-CODE
           END-IF
           GOBACK.
