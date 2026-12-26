# API 570 piping screen: worked examples (#5910)

Module: `digitalmodel.asset_integrity.api570_piping`. Tests:
`tests/asset_integrity/test_api570_piping_5910.py`. All inputs are synthetic.
The allowable stresses are round made-up values, not ASME B31.3 Table A-1
values. Outside diameters and schedule 40 walls are the public ASME B36.10M
dimensions.

Equations: rates API 570 (5th ed.) §7.1.2; remaining life §7.2; interval §6.3.3 and the
class table; t = PD/(2(SEW + PY)), ASME B31.3-2024 304.1.2(a) eq. (3a); t_m = t + c,
304.1.1 eq. (2). Y = 0.4 and W = 1.0. Years = days / 365.25.

Material unknown in both cases. Candidate A: S = 115 MPa, E = 1.00 (S x E = 115.0).
Candidate B: S = 138 MPa, E = 0.85 (S x E = 117.3). Candidate A governs.

## NPS 2 (OD 60.3 mm), class 2, P = 2.0 MPa, structural minimum 1.800 mm

| Date | Wall (mm) |
|---|---|
| 2014-06-01 | 3.910 |
| 2020-06-01 | 3.700 |
| 2024-06-01 | 3.300 |

Table 1. NPS 2 readings (synthetic).

- LT = 0.610 / (3653 / 365.25) = 0.060992 mm/yr. ST = 0.400 / 4.000 = 0.100 mm/yr.
  The short-term rate governs.
- t = 120.6 / 231.6 = 0.521 mm. The structural minimum of 1.800 mm exceeds it,
  so t_min = 1.800 mm.
- RL = 1.500 / 0.100 = 15.0 yr. Half of RL is 7.5 yr, below the class 2 maximum
  of 10 yr. The next inspection is 2024-06-01 + 2739 d = 2031-12-01.

## NPS 3 (OD 88.9 mm), class 2, P = 10.0 MPa, structural minimum 2.000 mm

| Date | Wall (mm) |
|---|---|
| 2016-03-01 | 5.490 |
| 2021-03-01 | 5.100 |
| 2024-03-01 | 4.950 |

Table 2. NPS 3 readings (synthetic).

- LT = 0.540 / 8.000 = 0.0675 mm/yr. ST = 0.150 / (1096 / 365.25) = 0.049989 mm/yr.
  The long-term rate governs.
- t = 889 / 238 = 3.735 mm. This exceeds the structural minimum of 2.000 mm,
  so t_min = 3.735 mm.
- RL = (4.950 − 889/238) / 0.0675 = 17.995643 yr. Half of RL
  is 8.997821 yr, below 10 yr. 8.997821 × 365.25 = 3286.454 d, floored to 3286 d.
  The next inspection is 2024-03-01 + 3286 d = 2033-02-28. Rounding RL to 18.000 yr
  first would give floor(3287.25) = 3287 d and 2033-03-01, so the unrounded value
  is carried.

The [inspection example](pipeline-inspection-example.md) checks the rate,
remaining life and half-life arithmetic. The [pressure example](../process-piping/pressure-aware-sizing.md)
checks the pressure equation and addition of allowances. Verification of
the class limits and default factors against the licensed editions is
not established. Confirm them for the material and edition in use.

Physical validation of these numbers against field data is not established.
They are synthetic and are checked only against the hand calculation above.
