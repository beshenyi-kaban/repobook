      ******************************************************************
      * REC-COLPOS   Collateral position (one row per ISIN per trade)   *
      *                                                                 *
      * VSAM KSDS, key COL-KEY (22).  Updated by REPO0210 (substitute), *
      * REPO0220 (mark) and REPO0250 (return).                          *
      ******************************************************************
       01  REC-COLPOS.
           05  COL-KEY.
               10  COL-TRD-ID        PIC X(10).
               10  COL-ISIN          PIC X(12).
           05  COL-CCY               PIC X(03).
           05  COL-FACE              PIC S9(15)V99    COMP-3.
           05  COL-CLEAN-PRC         PIC S9(09)V9(7)  COMP-3.
           05  COL-DIRTY-PRC         PIC S9(09)V9(7)  COMP-3.
           05  COL-MKT-VALUE         PIC S9(15)V99    COMP-3.
      *    COL-MKT-VALUE = COL-FACE * COL-DIRTY-PRC / 100  (in COL-CCY).
           05  COL-FX-TO-BASE        PIC S9(05)V9(9)  COMP-3.
           05  COL-MV-BASE           PIC S9(15)V99    COMP-3.
           05  COL-HAIRCUT-APPLIED   PIC S9(03)V9(5)  COMP-3.
           05  COL-EFF-VALUE         PIC S9(15)V99    COMP-3.
      *    Effective (post-haircut) value, in base ccy, used for
      *    margin / exposure calculations.
           05  COL-CONCENTRATION     PIC 9(03)V99     COMP-3.
           05  COL-LAST-MARK-DT      PIC 9(08).
           05  COL-AUDIT             PIC X(68).
