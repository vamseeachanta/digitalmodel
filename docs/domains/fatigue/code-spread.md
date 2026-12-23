# Fatigue S-N life: how far the codes lie apart

`code_sensitivity("sn_fatigue", ...)`, `code_sensitivity("sn_fatigue_damage", ...)` and `code_sensitivity("sn_fatigue_knee", ...)` run one welded detail through the S-N curves that `fatigue/sn_library.py` holds for DNV-RP-C203 (October 2011, Tables 2-1 to 2-3), API RP 2A-WSD (21st edition, clause 5.5.1 Table 5.5.1-1 and 5.5.2) and BS 7608:2014 (clause 16.2, Table 18). The result gives each code's value, its ratio to the chosen code and the step that differs. It does not say which code to use. No licensed text is held: only the constants, with their clause and table.

`sn_fatigue` (cycles to failure at one stress range) was already registered. This page adds the damage of one stress range block (`sn_fatigue_damage`) and the knee with its endurance (`sn_fatigue_knee`). A stress range history is the sum of its blocks, each run here. No existing engineering number changes.

## What main holds

- `fatigue/sn_library.py`: DNV-RP-C203, API RP 2A-WSD and BS 7608 curves, plus IIW, Eurocode 3, NORSOK, AWS and others. Curves without a confirmed source raise `UnconfirmedSNCurveError` and show as an unavailable row.
- `fatigue/damage.py`: `thickness_correction` and Miner damage.
- Curves in air for all three codes. In seawater with cathodic protection only DNV-RP-C203 is confirmed; API and BS rows are reported as unavailable.
- Not registered: DNV-RP-C203 class T and BS 7608 class TJ (no library curve), and the other standards of the library (they are not the three of this study).

## Worked case

Weld detail class D (DNV, BS), curve WJ (API), air, one block of 1 000 000 cycles at a stress range of 50.0 MPa. Hand-worked in `tests/code_sensitivity/test_sn_damage_codes.py`.

| Quantity | DNV-RP-C203 | API RP 2A-WSD | BS 7608 |
|---|---|---|---|
| log10 a1, m1 | 12.164, 3 | 12.480, 3 | 12.180, 3 |
| Knee | 52.642 MPa at 1e7 cycles | 67.091 MPa at 1e7 cycles | 31.166 MPa at 5e7 cycles |
| Slope applied at 50 MPa | 5 (below knee) | 5 (below knee) | 3 (above knee) |
| Allowable cycles, 16.000 mm | 1.2917e7 | 4.3167e7 | 1.2108e7 |
| Damage of the block, 16.000 mm | 0.0774 | 0.0232 | 0.0826 |
| Thickness factor, 32.000 mm | 1.051 (reference 25 mm, k 0.20) | 1.189 (reference 16 mm, k 0.25) | 1.064 (reference 25 mm, k 0.25) |
| Damage of the block, 32.000 mm | 0.0991 | 0.0551 | 0.0994 |

Table: S-N damage spread for the worked case. Damage has no fatigue factor; the verdict is damage at most 1.0.

At 16.000 mm API gives 0.30 times the DNV damage and BS gives 1.07 times. At 32.000 mm the API ratio rises to 0.56.

## Where the spread comes from

- **Detail class mapping.** The class is an input of each code (`dnv_class`, `api_class`, `bs_class`), because the codes classify one detail differently. Class D, WJ and class D are not the same detail; the table shows what each curve gives, not that they are equivalent. The intercept log a1 is the first cause in `sn_fatigue`: 12.164 against 12.480 is a factor of 2.07 on cycles at the same slope.
- **Slope change.** The knee is a different count and stress in each code. DNV and API change slope at 1e7 cycles, BS at 5e7. At 50 MPa the DNV and API curves are already on the shallow slope (5), BS is still on slope 3. Using the first slope for DNV would give 1.1670e7 cycles, 10.7 % fewer.
- **Thickness correction.** Each curve carries its own reference thickness and exponent, taken from the library. Below the reference no correction acts. At 32.000 mm the API curve, referenced at 16 mm, corrects most.
- **Environment.** The knee moves with the environment: DNV in seawater with cathodic protection has log a1 11.764 and the knee at 1e6 cycles, 83.432 MPa. API and BS have no confirmed curve there, so no spread is shown.
- **Convention.** The curves are library design curves for different stress definitions: API WJ is for tubular joints on hot spot stress, class D for a nominal stress detail. The library does not convert the stress definition, so the inputs must already be on each code's basis.

## Knee

| Quantity | DNV-RP-C203 | API RP 2A-WSD | BS 7608 |
|---|---|---|---|
| Knee stress range | 52.642 MPa | 67.091 MPa | 31.166 MPa |
| Endurance at the knee | 1e7 cycles | 1e7 cycles | 5e7 cycles |
| Slopes above and below | 3 and 5 | 3 and 5 | 3 and 5 |

Table: knee of the library curves in air; the endurance is the first segment evaluated at the knee stress.

## In short

For a 50 MPa block at 16.000 mm, API gives about a third of the DNV damage and BS about 7 % more, and the three curves do not agree on where the slope changes. Not compared: other stress definitions (hot spot against nominal), mean stress, variable amplitude below the knee beyond the block sum, and the design fatigue factor.
