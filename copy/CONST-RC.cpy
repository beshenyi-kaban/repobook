      ******************************************************************
      * CONST-RC   Standard return / error codes used across REPOxxxx   *
      ******************************************************************
       01  WS-RC.
           05  RC-OK                 PIC 9(04) VALUE 0000.
           05  RC-WARN               PIC 9(04) VALUE 0004.
           05  RC-ERROR              PIC 9(04) VALUE 0008.
           05  RC-FATAL              PIC 9(04) VALUE 0012.

       01  WS-FILE-STATUS.
           05  FS-OK                 PIC X(02) VALUE '00'.
           05  FS-EOF                PIC X(02) VALUE '10'.
           05  FS-DUP                PIC X(02) VALUE '02'.
           05  FS-NOTFND             PIC X(02) VALUE '23'.
           05  FS-DUPKEY             PIC X(02) VALUE '22'.

       01  WS-MSG-IDS.
           05  MSG-TRADE-INVALID     PIC X(08) VALUE 'RPB0001E'.
           05  MSG-MARGIN-CALL       PIC X(08) VALUE 'RPB0050I'.
           05  MSG-SUBST-OK          PIC X(08) VALUE 'RPB0210I'.
           05  MSG-FAIL-DETECTED     PIC X(08) VALUE 'RPB0900W'.
