       IDENTIFICATION DIVISION.
       PROGRAM-ID. REPO0150.
       AUTHOR.     REPOBOOK.
      ******************************************************************
      *  REPO0150   Day-count and accrual subroutine.                  *
      *                                                                *
      *  Called by REPO0300 (fee accrual) and REPO0250 (close-out).    *
      *                                                                *
      *  LINKAGE:                                                      *
      *      LK-FROM-DT   PIC 9(08)                                    *
      *      LK-TO-DT     PIC 9(08)                                    *
      *      LK-BASIS     PIC X(01)   A=ACT/360  B=ACT/365F  C=30/360  *
      *      LK-NOTIONAL  PIC S9(15)V99 COMP-3                         *
      *      LK-RATE      PIC S9(03)V9(7) COMP-3                       *
      *      LK-OUT-DAYS  PIC 9(05)                                    *
      *      LK-OUT-INT   PIC S9(15)V99 COMP-3                         *
      *      LK-OUT-RC    PIC 9(04)                                    *
      *                                                                *
      *  Convention: from-date inclusive, to-date exclusive (ACT/ACT   *
      *  ISDA style, also used by repo accrual).                       *
      ******************************************************************
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  WS-CALC.
           05  WS-DAYS              PIC S9(07) COMP-3.
           05  WS-DENOM             PIC 9(05)  COMP-3.
           05  WS-FACTOR            PIC S9(05)V9(11) COMP-3.
           05  WS-INT               PIC S9(15)V99    COMP-3.
           05  WS-FROM-J            PIC S9(09) COMP-3.
           05  WS-TO-J              PIC S9(09) COMP-3.

       01  WS-DATE-PARTS.
           05  WS-Y                 PIC 9(04).
           05  WS-M                 PIC 9(02).
           05  WS-D                 PIC 9(02).

       LINKAGE SECTION.
       01  LK-FROM-DT               PIC 9(08).
       01  LK-TO-DT                 PIC 9(08).
       01  LK-BASIS                 PIC X(01).
       01  LK-NOTIONAL              PIC S9(15)V99 COMP-3.
       01  LK-RATE                  PIC S9(03)V9(7) COMP-3.
       01  LK-OUT-DAYS              PIC 9(05).
       01  LK-OUT-INT               PIC S9(15)V99 COMP-3.
       01  LK-OUT-RC                PIC 9(04).

       PROCEDURE DIVISION USING LK-FROM-DT LK-TO-DT LK-BASIS
                                LK-NOTIONAL LK-RATE
                                LK-OUT-DAYS LK-OUT-INT LK-OUT-RC.

       0000-MAIN SECTION.
           MOVE 0 TO LK-OUT-RC
           EVALUATE LK-BASIS
               WHEN 'A'
                   PERFORM 1000-ACT-DAYS
                   MOVE 360 TO WS-DENOM
               WHEN 'B'
                   PERFORM 1000-ACT-DAYS
                   MOVE 365 TO WS-DENOM
               WHEN 'C'
                   PERFORM 2000-30-360-DAYS
                   MOVE 360 TO WS-DENOM
               WHEN OTHER
                   MOVE 8   TO LK-OUT-RC
                   GOBACK
           END-EVALUATE

           COMPUTE WS-FACTOR =
                   (WS-DAYS / WS-DENOM) * LK-RATE
           COMPUTE WS-INT ROUNDED =
                   LK-NOTIONAL * WS-FACTOR

           MOVE WS-DAYS  TO LK-OUT-DAYS
           MOVE WS-INT   TO LK-OUT-INT
           GOBACK.

       1000-ACT-DAYS SECTION.
      *    Convert both dates to integer (Gregorian day number) and
      *    subtract.  COBOL FUNCTION INTEGER-OF-DATE handles this.
           COMPUTE WS-FROM-J =
                   FUNCTION INTEGER-OF-DATE(LK-FROM-DT)
           COMPUTE WS-TO-J   =
                   FUNCTION INTEGER-OF-DATE(LK-TO-DT)
           COMPUTE WS-DAYS   = WS-TO-J - WS-FROM-J + 1.

       2000-30-360-DAYS SECTION.
      *    US 30/360 (Bond Basis).  Per ICMA / SIFMA:
      *      D1 = min(D1, 30)
      *      If D1 = 30 and D2 = 31 then D2 = 30
      *    Days = 360*(Y2-Y1) + 30*(M2-M1) + (D2-D1)
           MOVE LK-FROM-DT TO WS-DATE-PARTS
           MOVE WS-Y TO WS-FROM-J
           MOVE WS-M TO WS-TO-J
           MOVE WS-D TO WS-DENOM      *> reuse: D1
           IF WS-DENOM > 30
               MOVE 30 TO WS-DENOM
           END-IF
           COMPUTE WS-DAYS = -360 * WS-FROM-J - 30 * WS-TO-J - WS-DENOM
           MOVE LK-TO-DT TO WS-DATE-PARTS
           IF WS-DENOM = 30 AND WS-D = 31
               MOVE 30 TO WS-D
           END-IF
           COMPUTE WS-DAYS = WS-DAYS + 360 * WS-Y + 30 * WS-M + WS-D.
