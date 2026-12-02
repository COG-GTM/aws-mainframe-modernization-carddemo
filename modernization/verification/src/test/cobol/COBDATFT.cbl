       IDENTIFICATION DIVISION.
       PROGRAM-ID. COBDATFT.
      * Reference-only GnuCOBOL stand-in for app/asm/COBDATFT.asm
      * (s4.2 golden-set harness). Same branches as the Assembler:
      * type 1 (YYYYMMDD, no '-' at 5) to YYYY-MM-DD unless out type 2;
      * type 2 (YYYY-MM-DD) to YYYYMMDD unless out type 1; otherwise
      * 'INVALID INPUT'. Untouched output bytes keep their contents.
       DATA DIVISION.
       LINKAGE SECTION.
       COPY CODATECN.
       PROCEDURE DIVISION USING CODATECN-REC.
           EVALUATE TRUE
             WHEN CODATECN-TYPE = '1'
                  AND CODATECN-INP-DATE(5:1) NOT = '-'
                  AND CODATECN-OUTTYPE NOT = '2'
               MOVE CODATECN-INP-DATE(1:4) TO CODATECN-0UT-DATE(1:4)
               MOVE '-'                    TO CODATECN-0UT-DATE(5:1)
               MOVE CODATECN-INP-DATE(5:2) TO CODATECN-0UT-DATE(6:2)
               MOVE '-'                    TO CODATECN-0UT-DATE(8:1)
               MOVE CODATECN-INP-DATE(7:2) TO CODATECN-0UT-DATE(9:2)
             WHEN CODATECN-TYPE = '2'
                  AND CODATECN-OUTTYPE NOT = '1'
               MOVE CODATECN-INP-DATE(1:4) TO CODATECN-0UT-DATE(1:4)
               MOVE CODATECN-INP-DATE(6:2) TO CODATECN-0UT-DATE(5:2)
               MOVE CODATECN-INP-DATE(9:2) TO CODATECN-0UT-DATE(7:2)
             WHEN OTHER
               MOVE 'INVALID INPUT'        TO CODATECN-ERROR-MSG
           END-EVALUATE
           GOBACK.
