# SACS tripod test: matched case for SACS2OrcaFlex (#6070)

The converted tripod agrees with its sacinp in 24 checks. Two checks are
unsupported because the converter does not carry these inputs:

- the 120 kN horizontal wind load;
- the 45 m water depth (the converter writes its template value of 100 m).

No check fails. An unsupported check is not a pass, so the conversion is not
reported as fully covered.

| File | What it is |
|------|------------|
| `upstream_sacinp.tripod_test` | Byte-for-byte copy of `examples/sacinp.tripod_test` from [Asikraam/ocean-engineering-toolkit](https://github.com/Asikraam/ocean-engineering-toolkit/blob/3d45623eb8b5f4ebccff9aa7c8a19c506ff7be75/examples/sacinp.tripod_test), commit `3d45623e`, MIT licence. |
| `LICENSE.upstream` | The upstream MIT notice, Copyright (c) 2026 Aswal Ikraam Aritonang. It covers `upstream_sacinp.tripod_test` and the coordinates, connectivity and tube sizes that `sacinp.tripod_test` keeps. |
| `sacinp.tripod_test` | The same tripod rewritten in Bentley SACS fixed columns by digitalmodel (MIT). |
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

Every field sits in the columns of the Bentley SACS v26 input reference:

- `OPTIONS`: units `MN` (metric, kN) in columns 14-15;
- `LDOPT`: `+Z` vertical in 15-16, densities 1.025 and 7.849 t/m3 in
  17-24 and 25-32, mudline -45 m in 33-40, water depth 45 m in 41-48,
  `GLOB` in 49-52 and units `MN` in 53-54;
- header lines `GRUP`, `PGRUP`, `JOINT`, `MEMBER`, `PLATE` and `LOAD`;
- two `GRUP` cards, with E = 200 GPa, G = 80 GPa and yield 35.5 kN/cm2;
- one global `MEMBER OFFSETS` card on 201-202, with the ends pulled in by
  60 cm;
- one `PGRUP` and `PLATE` card: a 25.000 mm deck plate on 201-202-203,
  Poisson ratio 0.30 in 24-29 and yield 35.5 kN/cm2 in 30-35;
- load case 1: 3 x 500 kN downward at the leg tops;
- load case 2: 0.5 kN/m downward along base brace 101-102;
- load case 3: 3 x 40 kN in +X at the leg tops.

The PGRUP density 7.8490 sits in columns 73-78 of its 73-80 field. The
converter reads only columns 73-78. A value right-aligned in 73-80 would be
read as 7.84 t/m3 by the converter and as 7.849 t/m3 by digitalmodel's reader.

The deck exercises joint loads, one UNIF member load, a global offset and a
plate. It does not exercise CONC loads, SECT sections, segmented groups,
local offsets or English units. The tripod is a test geometry, not a design.

## Results

| Quantity | sacinp (digitalmodel reader) | Converted .yml | PyNite base reaction |
|----------|------------------------------|----------------|----------------------|
| Member mass | 199.8828 t | 199.8828 t (line masses) | n/a |
| Plate mass | 10.7713 t | 10.7713 t (6D buoy) | n/a |
| Self-weight | 2065.811 kN | 2065.811 kN | 2065.811 kN |
| Case 1 vertical | 1500.000 kN | 1500.000 kN (3 buoys, each matched by mass and position) | 1500.000 kN |
| Case 2 vertical | 12.123 kN | 12.123 kN (1 buoy, matched by mass and position) | 12.123 kN |
| Case 3 horizontal | 120.000 kN | not converted (unsupported) | 120.000 kN, base moment 1440.000 kN m |
| Water depth | 45 m (LDOPT) | 100 m, converter template (unsupported) | n/a |

The converted values agree within the check tolerances; they are not exact:

- positions agree within 0.001 m;
- lengths agree within 0.0001 m (largest error 0.000004 m);
- buoy masses agree within 0.000001 t.

The checks compare global positions. Each line end and buoy is placed
through its parent buoy, as OrcaFlex does. Each load and plate buoy must
also hang from `COG`, directly or through other buoys; a `Free`, `Fixed`
or `None` buoy transfers no weight to the structure and fails its check.

Horizontal forces and load couples (joint moments, and the couple of a UNIF
load whose intensities cancel) are counted per load, before any summing, so
opposing loads cannot cancel into a pass. Seastate LOADCN factors (overall
12-18, user LOAD 33-39) scale every LOAD card of their case. The reader
refuses PGRUP plate offsets (columns 10 and 36-41), and the frame analysis
refuses a sacinp case named `SW`, the name of its self-weight case.

Checks: `tests/orcaflex/test_sacs_matched_case.py` and
`tests/orcaflex/test_sacs_input.py`.
