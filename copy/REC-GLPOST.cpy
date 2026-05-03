      ******************************************************************
      * REC-GLPOST   GL posting record (sequential, sent to GL feed).   *
      *                                                                 *
      * One physical record per leg.  GL-AMOUNT is signed; positive =   *
      * debit, negative = credit (matches downstream GL convention).    *
      ******************************************************************
       01  REC-GLPOST.
           05  GL-POST-DT            PIC 9(08).
           05  GL-VALUE-DT           PIC 9(08).
           05  GL-BATCH-ID           PIC X(10).
           05  GL-SOURCE             PIC X(05) VALUE 'REPOB'.
           05  GL-ACCOUNT            PIC X(20).
           05  GL-CCY                PIC X(03).
           05  GL-AMOUNT             PIC S9(15)V99 COMP-3.
           05  GL-DR-CR              PIC X(01).
               88  GL-IS-DEBIT       VALUE 'D'.
               88  GL-IS-CREDIT      VALUE 'C'.
           05  GL-NARRATIVE          PIC X(40).
           05  GL-TRD-REF            PIC X(12).
           05  GL-USER               PIC X(08).
