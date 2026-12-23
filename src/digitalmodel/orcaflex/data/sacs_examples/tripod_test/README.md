# SACS tripod test: matched case for SACS2OrcaFlex (#6070)

| File | What it is |
|------|------------|
| `upstream_sacinp.tripod_test` | Verbatim copy of `examples/sacinp.tripod_test` from [Asikraam/ocean-engineering-toolkit](https://github.com/Asikraam/ocean-engineering-toolkit/blob/3d45623eb8b5f4ebccff9aa7c8a19c506ff7be75/examples/sacinp.tripod_test), commit `3d45623e`, MIT licence, Copyright (c) 2026 Aswal Ikraam Aritonang. |
| `sacinp.tripod_test` | The same tripod rewritten in SACS fixed columns by digitalmodel (MIT). |
| `tripod_test.yml` | OrcaFlex text data written by [SACS2OrcaFlex](https://github.com/Maurina98/SACS2OrcaFlex) 1.0.0, commit `2978783b`, MIT licence, default options. |
| `frame_analysis.json` | PyNite frame results from `python -m digitalmodel.orcaflex.sacs_frame_analysis sacinp.tripod_test`. |

## Why the sacinp was rewritten

The upstream file is not in SACS column format, so SACS2OrcaFlex does not
convert it. It reports "no usable MEMBER found":

- it has no GRUP cards, so no member has a section;
- its joint names sit one column off.

The rewrite keeps the upstream joint coordinates, member connectivity and
tube sizes:

- LEG: OD 120.000 cm, WT 3.500 cm;
- HOR: OD 60.000 cm, WT 1.750 cm.

It adds the following cards so that every converter path is exercised:

- `LDOPT`, with +Z vertical and steel density 7.849 t/m3;
- two `GRUP` cards, with E = 200 GPa and G = 80 GPa;
- one global `MEMBER OFFSETS` card on 201-202, with the ends pulled in by 60 cm;
- one `PGRUP` and `PLATE` card: a 25.000 mm deck plate on 201-202-203;
- load case 1: 3 x 500 kN downward at the leg tops;
- load case 2: 0.5 kN/m downward along base brace 101-102;
- load case 3: 3 x 40 kN in +X at the leg tops.

The tripod is a test geometry, not a design.

## Results

| Quantity | sacinp (digitalmodel reader) | Converted .yml | PyNite base reaction |
|----------|------------------------------|----------------|----------------------|
| Member mass | 199.8828 t | 199.8828 t (line masses) | n/a |
| Plate mass | 10.7713 t | 10.7713 t (6D buoy) | n/a |
| Self-weight | 2065.811 kN | 2065.811 kN | 2065.811 kN |
| Case 1 vertical | 1500.000 kN | 1500.000 kN (3 buoys) | 1500.000 kN |
| Case 2 vertical | 12.123 kN | 12.123 kN (1 buoy) | 12.123 kN |
| Case 3 horizontal | 120.000 kN | not converted | 120.000 kN, base moment 1440.000 kN m |

Checks: `tests/orcaflex/test_sacs_matched_case.py`.
