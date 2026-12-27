# Published top-tensioned riser design bases

Published top-tensioned riser (TTR) cases, held as printed (#7292). Load them with
`digitalmodel.data_systems.engineering_databases.load_ttr_design_bases`. The rows are not full
model inputs: `digitalmodel.subsea.riser.ttr_cases` takes every riser property from the caller.

| Row | Host | Water depth (m) | Riser length (m) | OD / wall (m) | Material | Top tension |
|---|---|---|---|---|---|---|
| `wirakusuma-2026-gendalo-gehem-1823m-ttr` | not stated | 1823 | 1823 | 0.450 / 0.030 | API 5L X65 | not printed |

Table 1. Rows in `data.json`. Source: Wirakusuma, Yolanda, Isyah, Al Ramadhani and Muis Alie,
*Static Strength Analysis of a Top-Tensioned Riser in the Gendalo-Gehem Oil and Gas Field*, Zona Laut
7(2) (2026), pp. 134-142, doi:10.62012/bgh27283, CC BY 4.0 (`sources.yml` gives the page of each value).

The row also holds the Table 2 material values (steel density 7850 kg/m3, yield strength 450 MPa,
tensile strength 535 MPa), the Table 1 observed environment (current 0.5 m/s, Tp 4.8 s, Hs 2.5 m,
wind 2.4 m/s), the section 3.1 external pressure (18.3245 MPa) and the Table 5 ranges studied
(current 0.27 to 1.00 m/s, internal pressure 5 to 25 MPa).

Not established, and listed in the row's `gaps`:

- the top tension: the paper states only that it exceeds the effective submerged weight;
- the host, the tensioner system, the riser string (single or dual casing) and its joints;
- the yield strength basis: X65 (65 ksi) converts to 448.2 MPa, and the paper prints 450 MPa;
- the seawater density and gravity behind the external pressure (the printed value implies
  1025.0 kg/m3 at standard gravity);
- the drag and inertia coefficients, and the quantity of the Table 3 force column, printed in MPa;
- the design internal pressure and contents density;
- the Table 4 results: the equivalent strain is printed as 1.90 to 3.73 with no unit, so no result is held.
