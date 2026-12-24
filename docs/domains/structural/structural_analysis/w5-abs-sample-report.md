# W5 sample: synthetic bulkhead panel, ABS buckling and scantlings

**PASS**: buckling (section 1) and scantlings (section 2) together.

## 1. Buckling, ABS 2024 3-2-A4/9.1

**PASS**: governing mode plate compression, utilisation 0.619 against 1.0 (ABS 2024 3-2-A4/9.1, 3-2-A4/3.1.1, 5.1).

| Mode | Clause | Working (MPa) | Allowable (MPa) | Utilisation | Result |
|---|---|---|---|---|---|
| plate compression | 3-2-A4/3.1.1, 5.1 | 100.0 | 161.5 | 0.619 | PASS |
| plate shear | 3-2-A4/3.1.2, 5.3 | 50.0 | 112.6 | 0.444 | PASS |
| stiffener column | 3-2-A4/3.3.1, 5.1 | 100.0 | 201.0 | 0.497 | PASS |
| stiffener torsion | 3-2-A4/3.3.2, 5.1 | 100.0 | 193.4 | 0.517 | PASS |
| stiffener web | 3-2-A4/3.3.3, 5.1 | 100.0 | 227.9 | 0.439 | PASS |

Table 1. Buckling modes; allowable is critical stress / beta, beta = 1.1 for the longitudinal (3-2-A4/9.1).

Flange width-to-thickness (3-2-A4/3.3.3): meets the limit of 15.

## 2. Bulkhead scantlings, ABS 2014 3-2-9

| Item | Clause | Actual | Required | Unit | Ratio | Result |
|---|---|---|---|---|---|---|
| plate thickness | 3-2-9/5.1 | 10.000 | 8.948 | mm | 0.895 | PASS |
| stiffener section modulus | 3-2-9/5.3 | 261.0 | 254.7 | cm3 | 0.976 | PASS |

Table 2. Scantlings; ratio is required / actual, passing at 1.0 or less.

Screening result. Verify with a qualified engineer before use.
