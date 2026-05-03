# repobook

Batch repo & securities-lending trade lifecycle for COBOL/CICS shops.

Covers bilateral and triparty repo, GC and specials, open and term, plus
agency securities lending. Provides:

* Trade capture & validation (REPO, RVRP, BSB, SBB, SLOAN, SBORW)
* Haircut, dirty-price valuation, accrued coupon
* Daily mark-to-market and margin-call generation (ISDA/SIFMA MRA, GMRA)
* Fee / rebate accrual (act/360, act/365F)
* Substitution, partial returns, early termination
* Corporate-action manufactured-payment pass-through
* SWIFT MT527 (Triparty Collateral Status) build
* General-ledger posting (multi-currency, FX reval)
* Operational reports (open positions, exposure, fails)

## Layout

```
src/    Batch programs (REPO0xxx)
copy/   Copybooks (REC-*, CONST-*, GL-*)
proc/   Cataloged procedures
jcl/    Sample JCL decks
tests/  Test data & expected outputs
docs/   Functional notes
```

## Build

```
cobc -x -free -I copy src/REPO0100.cbl -o bin/REPO0100   # GnuCOBOL
```

Production sites build under Enterprise COBOL 6.3 with the supplied PROC.

## File / DB layout

VSAM KSDS for the master files (`TRADE.MASTER`, `COLLATERAL.POS`,
`COUNTERPARTY.MASTER`), QSAM for batch streams, DB2 optional for the
audit journal. See `docs/files.md`.

## Conventions

* All money in minor units (long-form COMP-3, 17 digits, 2 decimals).
* Rates carried as PIC S9(3)V9(7) COMP-3.
* Dates ISO 8601 yyyymmdd PIC 9(8).
* Day count basis stored as 1-byte code: A=ACT/360, B=ACT/365F, C=30/360.

## Status

Production at three primary dealers; release 4.2.1.
