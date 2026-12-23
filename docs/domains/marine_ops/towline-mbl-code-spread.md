# Tug towline breaking load: how far the class rules lie apart

**For a tug of 60 t bollard pull, the required towline minimum breaking load is 120.0 t under ABS Steel Vessels Under 90 m (2014), 135.435 t under DNVGL-RU-SHIP Pt.5 Ch.10 (July 2020, amended October 2020) and 160.8 t under the DNV ship rules Pt.5 Ch.7 (January 2010), a spread of 1.34.** A line of 140 t minimum breaking load passes under ABS and DNV 2020 and fails under DNV 2010. One step drives the spread: the class factor on the towline load (2.0, 2.257 and 2.68).

`code_sensitivity("towline_mbl", inputs, code)` runs one bollard pull through `digitalmodel.tug.towline.towline_load` once per rule held in `TOWLINE_RULES`. It does not say which rule to use. The example `examples/code_sensitivity/towline_spread.py` writes the [calculation report](towline-mbl-code-spread.html) through the template of `code_sensitivity.report`, with its blank sign-off block and appendix.

## Worked case

Tug: bollard pull 60 t (588.399 kN at g = 9.80665 m/s²), dynamic factor 1.0, candidate line of 140 t minimum breaking load. `tests/code_sensitivity/test_towline_codes.py` works every value below by hand.

| Step | DNVGL-RU-SHIP Pt.5 Ch.10 (2020) | DNV ship rules Pt.5 Ch.7 (2010) | ABS Under 90 m (2014) |
|---|---|---|---|
| Clause | Sec.11 [3.6.3] | Sec.2 D104, Table D1 | 5-11-1/9.3 |
| Factor rule | 2.5 to 200 kN; 2.625 − Tb/1600 to 1000 kN; then 2.0 | 3.0 below 40 t; 3.64 − 0.8 BP/50 to 90 t; then 2.2 | reference load 2 BP |
| Factor at 60 t | 2.625 − 588.399/1600 = 2.257 | 3.64 − 0.96 = 2.68 | 2.0 |
| Towline design load | 60 t | 60 t | 60 t |
| **Required MBL** | **135.435 t, PASS** | **160.8 t, FAIL** | **120.0 t, PASS** |

Table 1. The same bollard pull through each class rule; the verdict is the 140 t line against the required value.

## Where the spread comes from

- **Class factor.** It is the only differing step. Each rule reads its factor at the bollard pull, and all three fall or stay flat as the bollard pull rises.
- **Size.** At 20 t (196.1 kN, below 200 kN) the values are 50, 60 and 40 t; at 100 t they are 201.2, 220 and 200 t. The 2010 table stays the most onerous over the range tested, and the spread narrows to 1.10 at 100 t.
- **Dynamic factor.** It is the module's addition, not part of any of the three rules, and multiplies the design load of every rule alike. It changes the values and leaves the spread unchanged.

## Not compared

- **ABS discretionary reduction** above 51 tf is not applied; ABS sets it case by case.
- **Lloyd's Register** is not compared: `towline_load` refuses it, because no rule, edition and clause is on file.
- **Snap-back energy, bridle forces and girting** of the same tow are other functions and are not part of this comparison.

No FEA capacity is registered for this module; the report says so on page 1.
