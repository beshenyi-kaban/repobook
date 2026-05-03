       IDENTIFICATION DIVISION.
       PROGRAM-ID. REPO0200.
       AUTHOR.     REPOBOOK.
      ******************************************************************
      *  REPO0200   Daily mark-to-market.                              *
      *                                                                *
      *  Walks all ACTIVE / PENDING trades in TRADE.MASTER, fetches    *
      *  end-of-day prices from PRICE-FEED (sequential), revalues      *
      *  collateral and writes back COL-MKT-VALUE / COL-EFF-VALUE.     *
      *                                                                *
      *  Effective value (post-haircut, base ccy) is what REPO0220     *
      *  uses to decide margin calls:                                  *
      *                                                                *
      *      mv          = face * dirty_price / 100                    *
      *      mv_base     = mv  * fx_to_base                            *
      *      eff_value   = mv_base * (1 - haircut)                     *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT TRADE-MST ASSIGN TO TRADEMST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS SEQUENTIAL
                  RECORD KEY   IS TRD-KEY
                  FILE STATUS  IS WS-FS-T.
           SELECT COL-POS   ASSIGN TO COLPOS
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS COL-KEY
                  FILE STATUS  IS WS-FS-C.
           SELECT PRICE-FD  ASSIGN TO PRICEFD
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS RANDOM
                  RECORD KEY   IS PR-KEY
                  FILE STATUS  IS WS-FS-P.
           SELECT FX-FD     ASSIGN TO FXFD
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS RANDOM
                  RECORD KEY   IS FX-KEY
                  FILE STATUS  IS WS-FS-F.

       DATA DIVISION.
       FILE SECTION.
       FD  TRADE-MST.
           COPY 'REC-TRADE'.
       FD  COL-POS.
           COPY 'REC-COLPOS'.
       FD  PRICE-FD.
       01  PRICE-REC.
           05  PR-KEY.
               10  PR-ISIN          PIC X(12).
               10  PR-DT            PIC 9(08).
           05  PR-CLEAN             PIC S9(09)V9(7) COMP-3.
           05  PR-DIRTY             PIC S9(09)V9(7) COMP-3.
           05  PR-CCY               PIC X(03).
       FD  FX-FD.
       01  FX-REC.
           05  FX-KEY.
               10  FX-CCY-PAIR      PIC X(06).
               10  FX-DT            PIC 9(08).
           05  FX-RATE              PIC S9(05)V9(9) COMP-3.

       WORKING-STORAGE SECTION.
       COPY 'CONST-RC'.

       01  WS-FS-T                  PIC X(02).
       01  WS-FS-C                  PIC X(02).
       01  WS-FS-P                  PIC X(02).
       01  WS-FS-F                  PIC X(02).
       01  WS-EOF-T                 PIC X(01) VALUE 'N'.

       01  WS-RUN-DT                PIC 9(08).
       01  WS-BASE-CCY              PIC X(03) VALUE 'USD'.

       01  WS-CALC.
           05  WS-MV                PIC S9(15)V9(4) COMP-3.
           05  WS-MV-BASE           PIC S9(15)V9(4) COMP-3.
           05  WS-EFF               PIC S9(15)V9(4) COMP-3.
           05  WS-FX                PIC S9(05)V9(9) COMP-3.

       01  WS-COUNTERS.
           05  WS-MARK-CT           PIC 9(09) COMP-3 VALUE 0.
           05  WS-NOPRICE-CT        PIC 9(09) COMP-3 VALUE 0.

       PROCEDURE DIVISION.
       0000-MAIN SECTION.
           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-RUN-DT
           OPEN I-O    TRADE-MST
                       COL-POS
                INPUT  PRICE-FD
                       FX-FD
           PERFORM 2000-PROCESS UNTIL WS-EOF-T = 'Y'
           CLOSE TRADE-MST COL-POS PRICE-FD FX-FD
           DISPLAY 'REPO0200 marks=' WS-MARK-CT
                   ' missing-price=' WS-NOPRICE-CT
           GOBACK.

       2000-PROCESS SECTION.
           READ TRADE-MST NEXT
               AT END
                   MOVE 'Y' TO WS-EOF-T
               NOT AT END
                   IF TRD-STAT-PENDING OR TRD-STAT-ACTIVE
                       PERFORM 2100-MARK-TRADE
                   END-IF
           END-READ.

       2100-MARK-TRADE SECTION.
      *    Fetch the latest price for this collateral ISIN.
           MOVE TRD-COLLAT-ISIN TO PR-ISIN
           MOVE WS-RUN-DT       TO PR-DT
           READ PRICE-FD
               INVALID KEY
                   ADD 1 TO WS-NOPRICE-CT
                   EXIT SECTION
           END-READ

      *    FX to base ccy.  Pair stored as <ccy><base>, e.g. EURUSD.
           STRING PR-CCY DELIMITED BY SIZE
                  WS-BASE-CCY DELIMITED BY SIZE
                  INTO FX-CCY-PAIR
           END-STRING
           MOVE WS-RUN-DT TO FX-DT
           IF PR-CCY = WS-BASE-CCY
               MOVE 1 TO WS-FX
           ELSE
               READ FX-FD
                   INVALID KEY
                       MOVE 1 TO WS-FX
               END-READ
               MOVE FX-RATE TO WS-FX
           END-IF

      *    Locate (or create) the collateral row.
           MOVE TRD-ID          TO COL-TRD-ID
           MOVE TRD-COLLAT-ISIN TO COL-ISIN
           READ COL-POS
               INVALID KEY
                   PERFORM 2200-INIT-COLPOS
           END-READ

           MOVE PR-CLEAN TO COL-CLEAN-PRC
           MOVE PR-DIRTY TO COL-DIRTY-PRC
           MOVE WS-FX    TO COL-FX-TO-BASE

      *    Market value in collateral ccy.
           COMPUTE WS-MV ROUNDED =
                   COL-FACE * COL-DIRTY-PRC / 100
           COMPUTE WS-MV-BASE ROUNDED =
                   WS-MV * WS-FX
           COMPUTE WS-EFF ROUNDED =
                   WS-MV-BASE * (1 - TRD-HAIRCUT)

           MOVE WS-MV       TO COL-MKT-VALUE
           MOVE WS-MV-BASE  TO COL-MV-BASE
           MOVE TRD-HAIRCUT TO COL-HAIRCUT-APPLIED
           MOVE WS-EFF      TO COL-EFF-VALUE
           MOVE WS-RUN-DT   TO COL-LAST-MARK-DT

           REWRITE REC-COLPOS
               INVALID KEY
                   DISPLAY 'COLPOS REWRITE ERR ' COL-KEY
           END-REWRITE

           IF TRD-STAT-PENDING
               MOVE 'A' TO TRD-STATUS
           END-IF
           MOVE WS-RUN-DT TO TRD-LAST-MTM-DT
           REWRITE REC-TRADE
           ADD 1 TO WS-MARK-CT.

       2200-INIT-COLPOS SECTION.
           INITIALIZE REC-COLPOS
           MOVE TRD-ID          TO COL-TRD-ID
           MOVE TRD-COLLAT-ISIN TO COL-ISIN
           MOVE PR-CCY          TO COL-CCY
           MOVE TRD-COLLAT-QTY  TO COL-FACE
           WRITE REC-COLPOS
               INVALID KEY
                   DISPLAY 'COLPOS WRITE ERR ' COL-KEY
           END-WRITE.
