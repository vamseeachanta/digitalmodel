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
The call checks the Table 4 inputs itself (NPS 12, X70, wall 0.0275 m,
contents 600 kg/m³, buoyancy 500 kg/m³, OD, ID and SMYS null), whatever
schema the directory holds. A missing, non-finite or differing value raises
`CatalogueValidationError`.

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

- NPS 12 gives OD 12.750 in in the [public pipe chart comparison](../../docs/domains/materials/line-pipe-walls.md#all-new-matches).
  The dimensional reference is ASME B36.10M-2004, Table 1, NPS 12.
  [Fluids 1.2.0](https://github.com/CalebBell/fluids/blob/1.2.0/fluids/piping.py)
  lists 323.8 mm for that size in `NPS40` and `S40o`, within 0.05 mm
  of the inch conversion. The schedule is not assumed.
- The [public grade matrix](../../src/digitalmodel/materials/grades.py)
  maps X70 to L485, SMYS 485 MPa on the API 5L 46th edition (2018),
  §9.3.2, Table 7 SI basis. The paper's product specification level is
  not established. Both standard references are indirect. The public
  lookups were checked on 2026-12-26.

### Hand checks for 92a/92b and 107a/107b

The uncoated pipe, steel density 7850 kg/m³, seawater density 1025 kg/m³
and continuous concentric buoyancy layer are **assumed**. With dimensions
in metres, OD D = 12.750 × 0.0254 = 0.323850 and ID d = D − 2 × 0.027500
= 0.268850. Steel area A = π × 0.027500 × (D − 0.027500) = 0.025602802 m².
The bare submerged mass per metre is 7850 A + 600 π d²/4 − 1025 π D²/4
= 200.9820 + 34.0613 − 84.4309 = 150.6124 kg/m.

For apparent mass ratio r (Table 10), each cubic metre of added buoyancy
material removes 1025 − 500 = 525 kg of submerged mass. The annulus needs
area B = (1 − r) × 150.6124 / 525. Solve π t (D + t) = B for radial thickness t.

| Cases | r | B (m²) | Hand t (m) | Table 11 (m) | Absolute difference (m) |
|---|---:|---:|---:|---:|---:|
| 92a, 92b | −1.50 | 0.717202 | 0.342567 | 0.34 | 0.002567 |
| 107a, 107b | −1.75 | 0.788922 | 0.364707 | 0.36 | 0.004707 |

Table 2. Both differences are below half the reported step (0.005 m).
Agreement at that precision cannot uniquely identify the pipe.

Gross area × SMYS = 0.025602802 × 485 = 12.41736 MN. Taken literally,
the Table 11 range 2265.41 to 2400.12 MN would be 182.44 to 193.29 times
that force. Gross yield gives a scale comparison only. An allowable load
and a corrected unit cannot be inferred. The design check remains unevaluated.
