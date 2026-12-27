# Published steel lazy-wave riser design bases

Published steel lazy-wave riser (SLWR) configurations, held as printed (#7290). Load them with
`digitalmodel.data_systems.engineering_databases.load_slwr_design_bases`. The rows are not full
model inputs: `data/steel_lazy_wave_risers/` holds the model-ready catalogue.

| Row | Host | Water depth (m) | Hang-off (deg from vertical) | Line length (m) | Riser OD / ID (m) | Buoys |
|---|---|---|---|---|---|---|
| `chen-2025-semisub-3000m-slwr` | semisubmersible | 3000 | 7 | 5102 | 0.356 / 0.256 | not stated |
| `chen-2025-semisub-3000m-sslwr` | semisubmersible | 3000 | 7 | 5102 | 0.356 / 0.256 | large (upper) and small (lower), Table 2 |
| `ogbeifun-2021-fpso-1500m-92a` | FPSO | 1500 | 12 | 2986.01 | not printed (12 in, 27.5 mm wall) | smeared, AMR -1.5, s_b 665.87 m |
| `ogbeifun-2021-fpso-1500m-92b` | FPSO | 1500 | 12 | 2890.03 | not printed (12 in, 27.5 mm wall) | smeared, AMR -1.5, s_b 627.47 m |
| `ogbeifun-2021-fpso-1500m-107a` | FPSO | 1500 | 12 | 3008.41 | not printed (12 in, 27.5 mm wall) | smeared, AMR -1.75, s_b 640.42 m |
| `ogbeifun-2021-fpso-1500m-107b` | FPSO | 1500 | 12 | 2916.61 | not printed (12 in, 27.5 mm wall) | smeared, AMR -1.75, s_b 607.04 m |

Table 1. Rows in `data.json`. Sources: Chen, Karuppanan, Perumal, Ovinis, Lim and Vijaya Kumar,
*A Novel Steel Lazy Wave Riser Configuration for Ultra-Deepwater*, Civil Engineering Journal 11(1)
(2025), doi:10.28991/CEJ-2025-011-01-03, CC BY 4.0; Ogbeifun, Oterkus, Race, Naik, Moorthy, Bhowmik
and Ingram, *A tabular optimisation technique for steel lazy wave riser*, IOP Conf. Ser.: Mater. Sci.
Eng. 1052 (2021) 012022, doi:10.1088/1757-899X/1052/1/012022, CC BY 3.0 (`sources.yml` gives the
page of each value).

The four Ogbeifun rows are the paper's optimum family (configurations 92 and 107, Table 10) for a
12 in X70 SLWR on a generic FPSO. Each row holds the Table 4 riser data (27.5 mm wall, 600 kg/m3
contents, 10 ksi design pressure, 500 kg/m3 buoyancy material, 12 kN.m/deg hang-off stiffness), the
lazy-wave inputs of Table 10 (sag bend elevation, arch height, apparent mass ratio), the Table 11
geometry (line length S_T, buoyant section length s_b, smeared thickness t_b) and the Table 5
design space: sag bend elevation 10 to 790 m, arch height 0 to 520 m and apparent mass ratio -0.10
to -3.25, 14 points each. The paper's OD, SMYS, top tension and touchdown soil are not established;
each row's `gaps` names them.

Each Chen row also carries the Table 1 pipe values (10 in nominal, 0.184 te/m, SMYS 448 MPa, allowable
tension 5000 kN, minimum bend radius 3.675 m), the Table 3 flex joint (0.305 m, 0.175 te/m,
EI 4.65e4 kN.m2, axial stiffness 4.73e6 kN/m, as printed, Poisson 0.3, Can 1) and the current
ranges studied (0.5 to 2.0 m/s, 0 to 180 deg). EA is Young's modulus (kN/m2) times area (m2), a
force in kN, so the kN/m value is not an EA; the equivalent EA is not established.

Not established for the Chen rows, and listed in each row's `gaps`:

- the wall thickness and size basis: a 10 in nominal size does not match the printed 0.356 m OD;
- the pipe bending stiffness, printed as 124.869 kN.m2; steel over this OD and ID gives about 1.2e5 kN.m2,
  so the row holds the printed text and `null`;
- the buoy inner diameter of 0.248 m, smaller than the riser OD;
- the minimum bend radius, which is 3.675 m in Table 1 and 3.75 m in the section 3.2 text;
- the touchdown soil, buoyancy section lengths and positions, contents and vessel motions;
- the buoy the conventional SLWR carries.

## Assumed pipe for the four Ogbeifun configurations

Use these estimates only to reproduce the buoyancy calculation. The published
OD, ID, SMYS and top-tension unit remain **not established**. The catalogue
keeps the three pipe fields null. The following call returns a separate
mapping keyed by row ID. It supplies no load or design verdict.
The call checks the Table 4 inputs itself (12 in, X70, wall 0.0275 m,
contents 600 kg/m³, buoyancy 500 kg/m³, OD, ID and SMYS null) and the
Table 11 buoyant lengths, whatever schema the directory holds. A missing,
non-finite or differing value raises `CatalogueValidationError`.

```python
from digitalmodel.data_systems.slwr_pipe import ogbeifun_pipe_estimates

estimates = ogbeifun_pipe_estimates("data/slwr_design_bases")
for row_id, result in estimates.items():
    print(row_id, result["status"], result["smeared_buoyancy_thickness_m"])
```

Ogbeifun et al. (2021), §3.1 and Table 4, give the 12 in designation, X70,
27.500 mm wall, contents density 600 kg/m³ and buoyancy density 500 kg/m³.
The paper citation and reuse terms are in [sources.yml](sources.yml).
Two interpretations are **assumed**.

- The printed "12-inch" is read as an outside diameter of 12.000 in
  (0.304800 m). The paper prints no OD. Its equation (16),
  Vol_b = π t_b s_b (OD + t_b), makes Vol_b / s_b of Table 11 the annulus
  area the authors used, and the hand check below reproduces it to within
  0.08 % at 12.000 in on all four rows. The OD that reproduces it exactly is
  0.30507 m (12.01 in). NPS 12 (OD 12.750 in, ASME B36.10M-2004 Table 1, via
  the [public pipe chart comparison](../../docs/domains/materials/line-pipe-walls.md#all-new-matches))
  passes the 5 mm thickness check but gives an area 5.48 % above Vol_b / s_b
  on every row, so Table 11 Vol_b contradicts NPS 12 and the call refuses it.
- The [public grade matrix](../../src/digitalmodel/materials/grades.py)
  maps X70 to L485, SMYS 485 MPa, on the API 5L 46th edition (2018), §9.3.2,
  Table 7 SI basis. The returned `smys_basis` names the PSL2 table, but the
  paper's product specification level is not established. The value does
  not depend on it: X70/L485 has a minimum yield of 485 MPa in PSL1 and PSL2.
  The standard reference is indirect. The public lookups were checked on
  2026-12-26.

### Hand checks for 92a/92b and 107a/107b

The uncoated pipe, steel density 7850 kg/m³, seawater density 1025 kg/m³
and continuous concentric buoyancy layer are **assumed**. With dimensions
in metres, OD D = 12.000 × 0.0254 = 0.304800 and ID d = D − 2 × 0.027500
= 0.249800. Steel area A = π × 0.027500 × (D − 0.027500) = 0.023957000 m².
The bare submerged mass per metre is 7850 A + 600 π d²/4 − 1025 π D²/4
= 188.0625 + 29.4053 − 74.7900 = 142.6778 kg/m.

For apparent mass ratio r (Table 10), each cubic metre of added buoyancy
material removes 1025 − 500 = 525 kg of submerged mass. The annulus needs
area B = (1 − r) × 142.6778 / 525. Solve π t (D + t) = B for radial thickness t.

| Cases | r | B (m²) | Hand t (m) | Table 11 t_b (m) | Difference (m) |
|---|---:|---:|---:|---:|---:|
| 92a, 92b | −1.50 | 0.679418 | 0.336978 | 0.34 | −0.003022 |
| 107a, 107b | −1.75 | 0.747360 | 0.358597 | 0.36 | −0.001403 |

Both differences are below half the reported step (0.005 m), but that check
alone cannot tell 12.000 in from 12.750 in (+0.002567 and +0.004707 m).
Table 11 Vol_b can:

| Case | Vol_b / s_b (m²) | B at 12.000 in | B at 12.750 in |
|---|---:|---:|---:|
| 92a | 452.76 / 665.87 = 0.67995 | 0.679418 (−0.08 %) | 0.717202 (+5.48 %) |
| 92b | 426.66 / 627.47 = 0.67997 | 0.679418 (−0.08 %) | 0.717202 (+5.48 %) |
| 107a | 479.01 / 640.42 = 0.74796 | 0.747360 (−0.08 %) | 0.788922 (+5.48 %) |
| 107b | 454.04 / 607.04 = 0.74796 | 0.747360 (−0.08 %) | 0.788922 (+5.48 %) |

The call refuses a difference of 0.5 % or more. The printed rounding of
Vol_b and s_b is below 0.003 %; the rest of the −0.08 % is left to the
assumed densities.

Gross area × SMYS = 0.023957000 × 485 = 11.619145 MN. Taken literally,
the Table 11 range 2265.41 to 2400.12 MN would be 194.97 to 206.57 times
that force. Gross yield gives a scale comparison only. An allowable load
and a corrected unit cannot be inferred. The design check remains unevaluated.
