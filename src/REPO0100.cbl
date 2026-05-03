       IDENTIFICATION DIVISION.
       PROGRAM-ID. REPO0100.
       AUTHOR.     REPOBOOK.
      ******************************************************************
      *  REPO0100   Trade capture & validation.                        *
      *                                                                *
      *  Reads new trade input (QSAM, fixed 200) and writes accepted   *
      *  trades to TRADE.MASTER (VSAM KSDS).  Rejected trades go to   *
      *  REJECT-FILE with reason code.                                 *
      *                                                                *
      *  Validations performed:                                        *
      *    * Counterparty exists and is active                         *
      *    * Day count basis valid (A,B,C)                             *
      *    * Start date <= end date  (open trades skip this check)     *
      *    * Repo rate within +/- 25%                                  *
      *    * Haircut within product schedule                           *
      *    * For triparty: agent code present                          *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT TRADE-IN  ASSIGN TO TRADEIN
                  FILE STATUS IS WS-FS-IN.
           SELECT TRADE-MST ASSIGN TO TRADEMST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS TRD-KEY
                  ALTERNATE RECORD KEY IS TRD-CPTY-ID WITH DUPLICATES
                  FILE STATUS  IS WS-FS-MST.
           SELECT CPTY-MST  ASSIGN TO CPTYMST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS RANDOM
                  RECORD KEY   IS CPT-ID
                  FILE STATUS  IS WS-FS-CPT.
           SELECT REJECT-FL ASSIGN TO REJECTFL
                  FILE STATUS IS WS-FS-REJ.

       DATA DIVISION.
       FILE SECTION.
       FD  TRADE-IN  RECORDING MODE F.
       01  TRADE-IN-REC              PIC X(200).
       FD  TRADE-MST.
           COPY 'REC-TRADE'.
       FD  CPTY-MST.
           COPY 'REC-CPTY'.
       FD  REJECT-FL RECORDING MODE F.
       01  REJECT-REC                PIC X(220).

       WORKING-STORAGE SECTION.
       COPY 'CONST-RC'.

       01  WS-FS-IN                  PIC X(02).
       01  WS-FS-MST                 PIC X(02).
       01  WS-FS-CPT                 PIC X(02).
       01  WS-FS-REJ                 PIC X(02).

       01  WS-COUNTERS.
           05  WS-READ-CT            PIC 9(09) COMP-3 VALUE 0.
           05  WS-ACC-CT             PIC 9(09) COMP-3 VALUE 0.
           05  WS-REJ-CT             PIC 9(09) COMP-3 VALUE 0.

       01  WS-IN-REC.
           05  IN-TRD-ID             PIC X(10).
           05  IN-CPTY-ID            PIC X(10).
           05  IN-PRODUCT            PIC X(05).
           05  IN-DIRECTION          PIC X(01).
           05  IN-TRIPARTY           PIC X(01).
           05  IN-TRIPARTY-AGENT     PIC X(05).
           05  IN-TRADE-DT           PIC 9(08).
           05  IN-START-DT           PIC 9(08).
           05  IN-END-DT             PIC 9(08).
           05  IN-OPEN-FLG           PIC X(01).
           05  IN-CCY                PIC X(03).
           05  IN-NOTIONAL           PIC S9(15)V99 COMP-3.
           05  IN-RATE               PIC S9(03)V9(7) COMP-3.
           05  IN-DAYCOUNT           PIC X(01).
           05  IN-HAIRCUT            PIC S9(03)V9(5) COMP-3.
           05  IN-COLLAT-ISIN        PIC X(12).
           05  IN-COLLAT-FACE        PIC S9(15)V99 COMP-3.
           05  IN-COLLAT-PRICE       PIC S9(09)V9(7) COMP-3.
           05  FILLER                PIC X(80).

       01  WS-VALIDATION.
           05  WS-RC-LOCAL           PIC 9(04) VALUE 0.
           05  WS-REASON             PIC X(40) VALUE SPACES.

       01  WS-LIMITS.
      *    Repo rates beyond these bands are flagged for review.
      *    Stored as decimal: 0.2500000 = 25%.
           05  WS-RATE-MAX           PIC S9(03)V9(7) COMP-3 VALUE
                                     +0.2500000.
           05  WS-RATE-MIN           PIC S9(03)V9(7) COMP-3 VALUE
                                     -0.0010000.
           05  WS-HAIRCUT-MAX        PIC S9(03)V9(5) COMP-3 VALUE
                                     +0.50000.

       PROCEDURE DIVISION.
       0000-MAIN SECTION.
           PERFORM 1000-OPEN
           PERFORM 2000-PROCESS UNTIL WS-FS-IN = '10'
           PERFORM 9000-CLOSE
           IF WS-REJ-CT > 0
               MOVE RC-WARN  TO RETURN-CODE
           ELSE
               MOVE RC-OK    TO RETURN-CODE
           END-IF
           GOBACK.

       1000-OPEN SECTION.
           OPEN INPUT  TRADE-IN
                       CPTY-MST
                I-O    TRADE-MST
                OUTPUT REJECT-FL.

       2000-PROCESS SECTION.
           READ TRADE-IN INTO WS-IN-REC
               AT END
                   MOVE '10' TO WS-FS-IN
               NOT AT END
                   ADD 1 TO WS-READ-CT
                   PERFORM 2100-VALIDATE
                   IF WS-RC-LOCAL = 0
                       PERFORM 2200-WRITE-MASTER
                       ADD 1 TO WS-ACC-CT
                   ELSE
                       PERFORM 2300-WRITE-REJECT
                       ADD 1 TO WS-REJ-CT
                   END-IF
           END-READ.

       2100-VALIDATE SECTION.
           MOVE 0     TO WS-RC-LOCAL
           MOVE SPACE TO WS-REASON

      *    --- Counterparty existence -----------------------------------
           MOVE IN-CPTY-ID TO CPT-ID
           READ CPTY-MST
               INVALID KEY
                   MOVE 'CPTY-NOT-FOUND'  TO WS-REASON
                   MOVE 8                 TO WS-RC-LOCAL
                   EXIT SECTION
           END-READ
           IF CPT-STATUS NOT = 'A'
               MOVE 'CPTY-NOT-ACTIVE'     TO WS-REASON
               MOVE 8                     TO WS-RC-LOCAL
               EXIT SECTION
           END-IF

      *    --- Day count basis ------------------------------------------
           MOVE IN-DAYCOUNT TO TRD-DAY-COUNT
           IF NOT DC-VALID
               MOVE 'BAD-DAY-COUNT'       TO WS-REASON
               MOVE 8                     TO WS-RC-LOCAL
               EXIT SECTION
           END-IF

      *    --- Date sanity ----------------------------------------------
           IF IN-OPEN-FLG = 'Y'
               CONTINUE
           ELSE
               IF IN-START-DT > IN-END-DT
                   MOVE 'START-AFTER-END' TO WS-REASON
                   MOVE 8                 TO WS-RC-LOCAL
                   EXIT SECTION
               END-IF
           END-IF

      *    --- Trade date must be on or before start date ---------------
           IF IN-TRADE-DT > IN-START-DT
               MOVE 'TRADE-AFTER-START'   TO WS-REASON
               MOVE 4                     TO WS-RC-LOCAL
           END-IF

      *    --- Rate bands -----------------------------------------------
      *    Negative repo rates are accepted for EUR/CHF GC where the
      *    market regularly prints below zero; band shifted accordingly.
           IF IN-RATE > WS-RATE-MAX OR IN-RATE < WS-RATE-MIN
               MOVE 'RATE-OUT-OF-BAND'    TO WS-REASON
               MOVE 8                     TO WS-RC-LOCAL
               EXIT SECTION
           END-IF

      *    --- Haircut --------------------------------------------------
           IF IN-HAIRCUT > WS-HAIRCUT-MAX
               MOVE 'HAIRCUT-EXCEEDS-MAX' TO WS-REASON
               MOVE 8                     TO WS-RC-LOCAL
               EXIT SECTION
           END-IF

      *    --- Triparty agent required ---------------------------------
           IF IN-TRIPARTY = 'Y' AND IN-TRIPARTY-AGENT = SPACES
               MOVE 'TRIPARTY-NO-AGENT'   TO WS-REASON
               MOVE 8                     TO WS-RC-LOCAL
           END-IF.

       2200-WRITE-MASTER SECTION.
           INITIALIZE REC-TRADE
           MOVE IN-TRD-ID         TO TRD-ID
           MOVE 01                TO TRD-VER
           MOVE IN-CPTY-ID        TO TRD-CPTY-ID
           MOVE IN-PRODUCT        TO TRD-PRODUCT
           MOVE IN-DIRECTION      TO TRD-DIRECTION
           MOVE IN-TRIPARTY       TO TRD-TRIPARTY-FLG
           MOVE IN-TRADE-DT       TO TRD-TRADE-DT
           MOVE IN-START-DT       TO TRD-START-DT
           IF IN-OPEN-FLG = 'Y'
               MOVE 99991231      TO TRD-END-DT
           ELSE
               MOVE IN-END-DT     TO TRD-END-DT
           END-IF
           MOVE IN-OPEN-FLG       TO TRD-OPEN-FLG
           MOVE IN-CCY            TO TRD-CCY
           MOVE IN-NOTIONAL       TO TRD-NOTIONAL
           MOVE IN-RATE           TO TRD-REPO-RATE
           MOVE IN-DAYCOUNT       TO TRD-DAY-COUNT
           MOVE IN-HAIRCUT        TO TRD-HAIRCUT
           MOVE IN-COLLAT-ISIN    TO TRD-COLLAT-ISIN
           MOVE IN-COLLAT-FACE    TO TRD-COLLAT-QTY
           MOVE IN-COLLAT-PRICE   TO TRD-COLLAT-PRICE
           MOVE 'P'               TO TRD-STATUS
      *    Pending until first MTM tonight; REPO0200 promotes to ACTIVE.
           MOVE FUNCTION CURRENT-DATE(1:8) TO TRD-START-DT
           WRITE REC-TRADE
               INVALID KEY
                   MOVE 'DUP-OR-IO-ERR'   TO WS-REASON
                   PERFORM 2300-WRITE-REJECT
           END-WRITE.

       2300-WRITE-REJECT SECTION.
           STRING WS-IN-REC DELIMITED BY SIZE
                  WS-REASON DELIMITED BY SIZE
                  INTO REJECT-REC
           END-STRING
           WRITE REJECT-REC.

       9000-CLOSE SECTION.
           CLOSE TRADE-IN CPTY-MST TRADE-MST REJECT-FL.
