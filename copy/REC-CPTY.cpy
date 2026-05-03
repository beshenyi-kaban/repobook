      ******************************************************************
      * REC-CPTY    Counterparty master                                 *
      ******************************************************************
       01  REC-CPTY.
           05  CPT-ID                PIC X(10).
           05  CPT-LEI               PIC X(20).
           05  CPT-NAME              PIC X(60).
           05  CPT-COUNTRY           PIC X(02).
           05  CPT-RATING            PIC X(04).
           05  CPT-MTA               PIC S9(11)V99    COMP-3.
           05  CPT-THRESHOLD         PIC S9(11)V99    COMP-3.
           05  CPT-CSA-CCY           PIC X(03).
           05  CPT-AGREEMENT         PIC X(05).
               88  CPT-GMRA-2000     VALUE 'GMR00'.
               88  CPT-GMRA-2011     VALUE 'GMR11'.
               88  CPT-MRA-1996      VALUE 'MRA96'.
               88  CPT-OSLA          VALUE 'OSLA0'.
           05  CPT-NETTING           PIC X(01).
               88  CPT-NETS-OK       VALUE 'Y'.
           05  CPT-STATUS            PIC X(01).
           05  CPT-TAX-WHT-PCT       PIC S9(03)V9(4)  COMP-3.
           05  FILLER                PIC X(50).
