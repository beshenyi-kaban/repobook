      ******************************************************************
      * REC-TRADE   Repo / sec-lending master record                    *
      *                                                                 *
      * VSAM KSDS keyed on TRD-KEY (12).  Alt key on TRD-CPTY-ID for    *
      * counterparty browse.  Length 512.                               *
      ******************************************************************
       01  REC-TRADE.
           05  TRD-KEY.
               10  TRD-ID            PIC X(10).
               10  TRD-VER           PIC 9(02).
           05  TRD-CPTY-ID           PIC X(10).
           05  TRD-PRODUCT           PIC X(05).
      *        REPO  Classic repo (we are cash lender)
      *        RVRP  Reverse repo (we are cash borrower)
      *        BSB   Buy / sell-back
      *        SBB   Sell / buy-back
      *        SLOAN Securities loan (we are lender)
      *        SBORW Securities borrow (we are borrower)
           05  TRD-DIRECTION         PIC X(01).
               88  TRD-DIR-WE-LEND   VALUE 'L'.
               88  TRD-DIR-WE-BORROW VALUE 'B'.
           05  TRD-TRIPARTY-FLG      PIC X(01).
               88  TRD-IS-TRIPARTY   VALUE 'Y'.
           05  TRD-TRADE-DT          PIC 9(08).
           05  TRD-START-DT          PIC 9(08).
           05  TRD-END-DT            PIC 9(08).
      *    For open repo TRD-END-DT carries 99991231.
           05  TRD-OPEN-FLG          PIC X(01).
           05  TRD-CCY               PIC X(03).
           05  TRD-NOTIONAL          PIC S9(15)V99 COMP-3.
           05  TRD-REPO-RATE         PIC S9(03)V9(7) COMP-3.
           05  TRD-DAY-COUNT         PIC X(01).
               88  DC-ACT-360        VALUE 'A'.
               88  DC-ACT-365F       VALUE 'B'.
               88  DC-30-360         VALUE 'C'.
               88  DC-VALID          VALUES 'A' THRU 'D'.
           05  TRD-HAIRCUT           PIC S9(03)V9(5) COMP-3.
      *    Haircut as decimal, e.g. 0.02000 = 2%.
           05  TRD-COLLAT-ISIN       PIC X(12).
           05  TRD-COLLAT-QTY        PIC S9(13)V9(4) COMP-3.
           05  TRD-COLLAT-PRICE      PIC S9(09)V9(7) COMP-3.
      *    Dirty (full) price per 100 nominal.
           05  TRD-MARGIN-THRESH     PIC S9(11)V99    COMP-3.
           05  TRD-MARGIN-MTA        PIC S9(11)V99    COMP-3.
           05  TRD-STATUS            PIC X(01).
               88  TRD-STAT-PENDING  VALUE 'P'.
               88  TRD-STAT-ACTIVE   VALUE 'A'.
               88  TRD-STAT-MATURED  VALUE 'M'.
               88  TRD-STAT-TERM     VALUE 'T'.
               88  TRD-STAT-CLOSED   VALUES 'A' THRU 'T'.
           05  TRD-LAST-MTM-DT       PIC 9(08).
           05  TRD-ACCR-INT          PIC S9(13)V99    COMP-3.
           05  TRD-AUDIT.
               10  TRD-CRT-USR       PIC X(08).
               10  TRD-CRT-TS        PIC X(26).
               10  TRD-UPD-USR       PIC X(08).
               10  TRD-UPD-TS        PIC X(26).
           05  FILLER                PIC X(64).
