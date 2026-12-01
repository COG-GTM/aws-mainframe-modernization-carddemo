       IDENTIFICATION DIVISION.
       PROGRAM-ID. CRDUPTST.
      ******************************************************************
      * Drives COCRDUPC, with its CICS commands stubbed by cics_stub.py,
      * through the CCUP pseudo-conversation the way a 3270 user does:
      * open CCUP, fetch a card, edit it, confirm with PF5. Then checks
      * the record that was rewritten to the one-record CARDDAT file.
      ******************************************************************
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY HXCICS.
       COPY DFHAID.
       COPY COCRDUP.
       COPY CVACT02Y.
       01  WS-COMMAREA                     PIC X(2000).
       01  WS-AID                          PIC X.
       01  WS-FAILURES                     PIC 9(4) VALUE 0.
       01  WS-CHECK.
           05  WS-LABEL                    PIC X(20).
           05  WS-ACTUAL                   PIC X(50).
           05  WS-EXPECTED                 PIC X(50).

       PROCEDURE DIVISION.
       0000-MAIN.
           PERFORM 1000-TEST-NAME-CHANGE
           PERFORM 2000-TEST-STATUS-EXPIRY-CHANGE
           PERFORM 3000-TEST-CONCURRENT-CVV-CHANGE
           IF WS-FAILURES = 0
              DISPLAY 'ALL TESTS PASSED'
              MOVE 0 TO RETURN-CODE
           ELSE
              DISPLAY WS-FAILURES ' CHECK(S) FAILED'
              MOVE 1 TO RETURN-CODE
           END-IF
           STOP RUN.

       1000-TEST-NAME-CHANGE.
           DISPLAY 'TEST 1: change embossed name, CVV 123 on file'
           MOVE '4111111111111111'  TO CARD-NUM
           MOVE 42                  TO CARD-ACCT-ID
           MOVE 123                 TO CARD-CVV-CD
           MOVE 'JOHN DOE'          TO CARD-EMBOSSED-NAME
           MOVE '2027-05-31'        TO CARD-EXPIRAION-DATE
           MOVE 'Y'                 TO CARD-ACTIVE-STATUS
           PERFORM 8000-FETCH-CARD
           MOVE 'JANE DOE'          TO CRDNAMEI
           PERFORM 8100-CONFIRM-AND-SAVE
           MOVE HX-CARD-REC         TO CARD-RECORD
           PERFORM 8200-CHECK-SAVED
           MOVE 'cvv'               TO WS-LABEL
           MOVE CARD-CVV-CD         TO WS-ACTUAL
           MOVE '123'               TO WS-EXPECTED
           PERFORM 9000-ASSERT
           MOVE 'name'              TO WS-LABEL
           MOVE CARD-EMBOSSED-NAME  TO WS-ACTUAL
           MOVE 'JANE DOE'          TO WS-EXPECTED
           PERFORM 9000-ASSERT
           MOVE 'expiry'            TO WS-LABEL
           MOVE CARD-EXPIRAION-DATE TO WS-ACTUAL
           MOVE '2027-05-31'        TO WS-EXPECTED
           PERFORM 9000-ASSERT
           MOVE 'status'            TO WS-LABEL
           MOVE CARD-ACTIVE-STATUS  TO WS-ACTUAL
           MOVE 'Y'                 TO WS-EXPECTED
           PERFORM 9000-ASSERT.

       2000-TEST-STATUS-EXPIRY-CHANGE.
           DISPLAY 'TEST 2: change status and expiry, CVV 007 on file'
           MOVE '5500000000000004'  TO CARD-NUM
           MOVE 7                   TO CARD-ACCT-ID
           MOVE 7                   TO CARD-CVV-CD
           MOVE 'ADA LOVELACE'      TO CARD-EMBOSSED-NAME
           MOVE '2026-01-15'        TO CARD-EXPIRAION-DATE
           MOVE 'Y'                 TO CARD-ACTIVE-STATUS
           PERFORM 8000-FETCH-CARD
           MOVE 'N'                 TO CRDSTCDI
           MOVE '2030'              TO EXPYEARI
           MOVE '11'                TO EXPMONI
           PERFORM 8100-CONFIRM-AND-SAVE
           MOVE HX-CARD-REC         TO CARD-RECORD
           PERFORM 8200-CHECK-SAVED
           MOVE 'cvv'               TO WS-LABEL
           MOVE CARD-CVV-CD         TO WS-ACTUAL
           MOVE '007'               TO WS-EXPECTED
           PERFORM 9000-ASSERT
           MOVE 'name'              TO WS-LABEL
           MOVE CARD-EMBOSSED-NAME  TO WS-ACTUAL
           MOVE 'ADA LOVELACE'      TO WS-EXPECTED
           PERFORM 9000-ASSERT
           MOVE 'expiry'            TO WS-LABEL
           MOVE CARD-EXPIRAION-DATE TO WS-ACTUAL
           MOVE '2030-11-15'        TO WS-EXPECTED
           PERFORM 9000-ASSERT
           MOVE 'status'            TO WS-LABEL
           MOVE CARD-ACTIVE-STATUS  TO WS-ACTUAL
           MOVE 'N'                 TO WS-EXPECTED
           PERFORM 9000-ASSERT.

       3000-TEST-CONCURRENT-CVV-CHANGE.
           DISPLAY 'TEST 3: CVV changed by someone else before PF5'
           MOVE '4111111111111111'  TO CARD-NUM
           MOVE 42                  TO CARD-ACCT-ID
           MOVE 123                 TO CARD-CVV-CD
           MOVE 'JOHN DOE'          TO CARD-EMBOSSED-NAME
           MOVE '2027-05-31'        TO CARD-EXPIRAION-DATE
           MOVE 'Y'                 TO CARD-ACTIVE-STATUS
           PERFORM 8000-FETCH-CARD
           MOVE 'JANE DOE'          TO CRDNAMEI
           MOVE DFHENTER            TO WS-AID
           PERFORM 8900-SEND-SCREEN
           MOVE '456'               TO HX-CARD-REC(28:3)
           MOVE DFHPF5              TO WS-AID
           PERFORM 8900-SEND-SCREEN
           MOVE HX-CARD-REC         TO CARD-RECORD
           MOVE 'rewrites'          TO WS-LABEL
           MOVE HX-REWRITE-COUNT    TO WS-ACTUAL
           MOVE '0000'              TO WS-EXPECTED
           PERFORM 9000-ASSERT
           MOVE 'cvv'               TO WS-LABEL
           MOVE CARD-CVV-CD         TO WS-ACTUAL
           MOVE '456'               TO WS-EXPECTED
           PERFORM 9000-ASSERT
           MOVE 'name'              TO WS-LABEL
           MOVE CARD-EMBOSSED-NAME  TO WS-ACTUAL
           MOVE 'JOHN DOE'          TO WS-EXPECTED
           PERFORM 9000-ASSERT
           MOVE 'error msg'         TO WS-LABEL
           MOVE ERRMSGO             TO WS-ACTUAL
           MOVE 'Record changed by some one else. Please review'
                                    TO WS-EXPECTED
           PERFORM 9000-ASSERT.

      * Puts CARD-RECORD in CARDDAT, opens CCUP and fetches that card.
       8000-FETCH-CARD.
           MOVE CARD-RECORD         TO HX-CARD-REC
           MOVE 0                   TO HX-REWRITE-COUNT
           MOVE SPACES              TO CCRDUPAI
           MOVE 0                   TO EIBCALEN
           MOVE DFHENTER            TO WS-AID
           PERFORM 8900-SEND-SCREEN
           MOVE CARD-NUM            TO CARDSIDI
           MOVE CARD-ACCT-ID        TO ACCTSIDI
           PERFORM 8900-SEND-SCREEN.

      * Enter shows the edited fields for review, PF5 saves them.
       8100-CONFIRM-AND-SAVE.
           MOVE DFHENTER            TO WS-AID
           PERFORM 8900-SEND-SCREEN
           MOVE DFHPF5              TO WS-AID
           PERFORM 8900-SEND-SCREEN.

       8200-CHECK-SAVED.
           MOVE 'rewrites'          TO WS-LABEL
           MOVE HX-REWRITE-COUNT    TO WS-ACTUAL
           MOVE '0001'              TO WS-EXPECTED
           PERFORM 9000-ASSERT.

      * One CICS task: the screen as it stands is received, COCRDUPC
      * runs with fresh storage, and the map it sends is the new screen.
       8900-SEND-SCREEN.
           MOVE WS-AID              TO EIBAID
           MOVE CCRDUPAI            TO HX-MAP-IN
           CALL 'COCRDUPC' USING WS-COMMAREA
           CANCEL 'COCRDUPC'
           MOVE HX-COMMAREA         TO WS-COMMAREA
           MOVE LENGTH OF WS-COMMAREA TO EIBCALEN
           MOVE HX-MAP-OUT          TO CCRDUPAI
           DISPLAY '  screen: ' FUNCTION TRIM(INFOMSGO)
                   ' ' FUNCTION TRIM(ERRMSGO).

       9000-ASSERT.
           IF WS-ACTUAL = WS-EXPECTED
              DISPLAY '  ok     ' WS-LABEL ' "'
                      FUNCTION TRIM(WS-ACTUAL TRAILING) '"'
           ELSE
              ADD 1 TO WS-FAILURES
              DISPLAY '  FAILED ' WS-LABEL ' expected "'
                      FUNCTION TRIM(WS-EXPECTED TRAILING) '" got "'
                      FUNCTION TRIM(WS-ACTUAL TRAILING) '"'
           END-IF.
