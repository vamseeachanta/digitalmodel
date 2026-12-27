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
