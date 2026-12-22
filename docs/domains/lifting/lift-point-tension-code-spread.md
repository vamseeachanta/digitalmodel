# Lift-point member in tension: how far the codes lie apart

**For one 40 t offshore lift on a single lift point with a 4000 mm² net section of 355 MPa steel, the tension utilisation is 0.749 under DNVGL-ST-N001 (2016-06), 0.921 under API RP 2A-WSD (21st edition) and 1.044 under DNV 2.7-3 (2011-05), a spread of 1.39.** The member passes under N001 and API RP 2A-WSD and fails under DNV 2.7-3. Two steps drive the spread: the load factor (2.36, 3.21 and 2.0) and the stress limit (0.87, 0.85 and 0.60 of yield).

`code_sensitivity("lift_point_tension", inputs, code)` runs one lift through the load factors of `digitalmodel.lifting_lug.code_checks`: `n001_load_factors`, `dnv_273_load_factors` and `api_rp_2a_wsd_lift_load_factor`, with each code's stress limit. It does not say which code to use. The padeye bearing and tear-out of the same lift are the `lifting_padeye` entry. The example `examples/code_sensitivity/lift_point_spread.py` writes the [calculation report](lift-point-tension-code-spread.html) through the template of `code_sensitivity.report`, with its blank sign-off block and appendix.

## Worked case

Lift: 40 t gross mass, offshore, one lift point, DNV 2.7-3 operational class R60. Member: net section 4000 mm², yield 355 MPa. Static load 40 × 9.81 = 392.4 kN, static stress 98.1 MPa. `tests/code_sensitivity/test_lift_point_codes.py` works every value below by hand.

| Step | DNVGL-ST-N001 (2016-06) | DNV 2.7-3 (2011-05) | API RP 2A-WSD (21st edition) |
|---|---|---|---|
| Dynamic or design factor | 1 + 0.25 √(100/40) = 1.395 (Table 16-1) | 1.4 + 0.8 √(50/40) = 2.294 (Table 3-4, R60) | 2.0, lift point offshore, includes the dynamic effect (2.4.2.c) |
| Other factors | skew 1.0; consequence 1.30 (Table 16-5); load 1.30 (16.8.2.4) | single lift point 1.4 (3.5.4) | none |
| Total factor on the static load | 2.358 | 3.212 | 2.000 |
| Design tension | 925.3 kN | 1,260.5 kN | 784.8 kN |
| Stress limit | yield / 1.15 = 308.7 MPa (5.9.8.4) | 0.85 yield = 301.75 MPa (3.4.3) | 0.6 yield = 213.0 MPa (2.4.2.d, 3.2.1) |
| **Utilisation** | **0.749, PASS** | **1.044, FAIL** | **0.921, PASS** |

Table 1. The same lift and net section through each code.

## Where the spread comes from

- **Load factor.** DNV 2.7-3 has the largest factor on the static load (3.21). Below 50 t its design factor rises with √(50/m), and the 1.4 lift-point factor comes on top. N001 combines a smaller dynamic factor with 1.30 × 1.30. API RP 2A-WSD sets a single minimum of 2.0 offshore.
- **Stress limit.** API RP 2A-WSD checks at the basic allowable of 0.6 yield, so its margin sits on the resistance. N001 and 2.7-3 allow 0.87 and 0.85 of yield. The comparison names the stress limit as API's largest differing step.
- **Site and size.** For an onshore lift, N001 falls to 1.10 × 1.69 = 1.859 and API to 1.0. DNV 2.7-3 has no onshore entry and does not change. At 300 t offshore, N001 takes 1.25 × 1.69 and 2.7-3 takes 2.2 × 1.4; both 2.7-3 and API RP 2A-WSD then fail for a 25 000 mm² section.

## Not compared

- **Lifts on 2 to 4 slings** are not compared. DNV 2.7-3 applies the sling share and angle to the static load per lift point, and N001 applies only the skew factor, so the codes would not be checking the same member load.
- **Bending, combined stress and welds** of the lift point are not checked here.
- **ASME BTH-1 (2023)** and **DNV-ST-0378** are not compared, because digitalmodel holds no function for them.

No FEA capacity is registered for this module; the report says so on page 1.
