# Published steel lazy-wave riser design bases

Published steel lazy-wave riser (SLWR) configurations, held as printed (#7290). Load them with
`digitalmodel.data_systems.engineering_databases.load_slwr_design_bases`. The rows are not full
model inputs: `data/steel_lazy_wave_risers/` holds the model-ready catalogue.

| Row | Host | Water depth (m) | Hang-off (deg from vertical) | Line length (m) | Riser OD / ID (m) | Buoys |
|---|---|---|---|---|---|---|
| `chen-2025-semisub-3000m-slwr` | semisubmersible | 3000 | 7 | 5102 | 0.356 / 0.256 | not stated |
| `chen-2025-semisub-3000m-sslwr` | semisubmersible | 3000 | 7 | 5102 | 0.356 / 0.256 | large (upper) and small (lower), Table 2 |

Table 1. Rows in `data.json`. Source: Chen, Karuppanan, Perumal, Ovinis, Lim and Vijaya Kumar,
*A Novel Steel Lazy Wave Riser Configuration for Ultra-Deepwater*, Civil Engineering Journal 11(1)
(2025), doi:10.28991/CEJ-2025-011-01-03, CC BY 4.0 (`sources.yml` gives the page of each value).

Each row also carries the Table 1 pipe values (10 in nominal, 0.184 te/m, SMYS 448 MPa, allowable
tension 5000 kN, minimum bend radius 3.675 m), the Table 3 flex joint (0.305 m, 0.175 te/m,
EI 4.65e4 kN.m2, EA 4.73e6 kN/m, Poisson 0.3, Can 1) and the current ranges studied (0.5 to 2.0 m/s,
0 to 180 deg).

Not established, and listed in each row's `gaps`:

- the wall thickness and size basis: a 10 in nominal size does not match the printed 0.356 m OD;
- the pipe bending stiffness, printed as 124.869 kN.m2; steel over this OD and ID gives about 1.2e5 kN.m2,
  so the row holds the printed text and `null`;
- the buoy inner diameter of 0.248 m, smaller than the riser OD;
- the minimum bend radius, which is 3.675 m in Table 1 and 3.75 m in the section 3.2 text;
- the touchdown soil, buoyancy section lengths and positions, contents and vessel motions;
- the buoy the conventional SLWR carries.
