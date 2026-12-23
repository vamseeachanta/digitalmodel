# API 570 piping screen: worked examples (#5910)

Code: `src/digitalmodel/asset_integrity/api570_piping.py` (MCP entry `run_tool`, tool name `api570_piping_inspection`).
Tests: `tests/asset_integrity/test_api570_piping.py`. Both examples use synthetic readings on public pipe sizes (ASME B36.19 outside diameters). Material records are treated as missing in both.

Basis, values and clause numbers only:

- Rates, API 570 4th ed. 7.1.1: LT = (t_initial − t_actual) / years, ST = (t_previous − t_actual) / years. The larger governs. Readings are never pooled into an average or a regression.
- t-min, ASME B31.3-2024: t = PD / (2(SEW + PY)), eq. (3a) in 304.1.2(a). t_m = t + c, eq. (2) in 304.1.1. t-min = max(t_m, structural minimum). With unknown material, the lowest S × E among the stated candidates governs.
- Interval, API 570 4th ed. 6.3.3 and Table 2: the lesser of RL/2 and the class maximum (class 2: 10 yr, assumed). The next date is the last reading date + floor(interval × 365.25) days.
- Library allowables (assumed): S = min(ST/3, 2SY/3) at ≤ 38 °C, from public ASTM minimum strengths (302.3.2 basis). TP304/316 give 75/30 ksi → 20.0 ksi = 137.9 MPa. TP304L/316L give 70/25 ksi → 16.7 ksi = 115.14 MPa. E is 1.00 for seamless and 0.85 for A312 welded. Above 38 °C the user must state S, because the tool refuses the library value there.
- Defaults the tool states: Y = 0.4 (≤ 482 °C), W = 1.0 (≤ 427 °C), allowances 0.

## Example A: NPS 2 (OD 60.3 mm), material unknown (TP304 or TP304L)

Inputs: P = 1.5 MPa, T = 38 °C, structural minimum 1.8 mm (synthetic), class 2.
Readings: 2012-03-15 3.85 mm; 2020-03-15 3.69 mm; 2024-03-15 3.29 mm.

| Step | Hand check | Tool |
|---|---|---|
| Years | 4383 d / 365.25 = 12.0; 1461 d / 365.25 = 4.0 | |
| LT | (3.85 − 3.29) / 12.0 = 0.0467 mm/yr | 0.046667 |
| ST | (3.69 − 3.29) / 4.0 = 0.100 mm/yr | 0.100 |
| Governing | ST > LT (2.14×): short-term governs | 0.100, `short_term` |
| Governing S | TP304L 115.14 MPa < TP304 137.90 MPa | TP304L |
| t | 1.5 × 60.3 / (2 × (115.14 + 0.6)) = 90.45 / 231.48 = 0.391 mm | 0.39074 |
| t-min | max(0.391, 1.8) = 1.8 mm, structural | 1.8, `structural` |
| RL | (3.29 − 1.80) / 0.100 = 14.9 yr | 14.9 |
| Interval | min(14.9 / 2, 10) = 7.45 yr, half-life | 7.45 |
| Next date | 2024-03-15 + floor(2721.1) = 2721 d → 2031-08-27 | 2031-08-27 |

The spike matters. A pooled mean of the two interval rates, 0.02 and 0.10 mm/yr, is 0.06 mm/yr. The long-term rate alone gives RL 31.9 yr and a 10-yr interval. The governing short-term rate gives 14.9 yr and 7.45 yr. The tool warns with both remaining lives.

## Example B: NPS 3 (OD 88.9 mm), material unknown (TP304L, TP316L seamless or TP316L welded)

Inputs: P = 4.0 MPa, T = 38 °C, structural minimum 1.3 mm (synthetic), class 2.
Readings: 2016-05-01 3.00 mm; 2021-05-01 2.80 mm; 2025-05-01 2.65 mm.

| Step | Hand check | Tool |
|---|---|---|
| Years | 3287 d / 365.25 = 8.9993; 1461 d = 4.0 | |
| LT | 0.35 / 8.9993 = 0.03889 mm/yr | 0.038892 |
| ST | 0.15 / 4.0 = 0.0375 mm/yr | 0.0375 |
| Governing | LT > ST: long-term governs, and the slower recent rate is not credited | 0.038892, `long_term` |
| Governing S × E | welded 115.14 × 0.85 = 97.87 MPa < 115.14 seamless | TP316L welded |
| t | 4.0 × 88.9 / (2 × (97.87 + 1.6)) = 355.6 / 198.94 = 1.787 mm | 1.787454 |
| t-min | max(1.787, 1.3) = 1.787 mm, pressure | 1.787454, `pressure` |
| RL | (2.65 − 1.787) / 0.03889 = 22.18 yr | 22.178 |
| Interval | min(22.18 / 2 = 11.09, 10) = 10 yr, class maximum | 10.0 |
| Next date | 2025-05-01 + floor(3652.5) = 3652 d → 2035-05-01 | 2035-05-01 |

The unknown material costs wall thickness here. If the pipe were confirmed as seamless TP316L, t would be 355.6 / (2 × (115.14 + 1.6)) = 1.523 mm, which is 0.26 mm less. Positive material identification (API 578) would settle it.

Screening result. Verify with a qualified engineer before use.
