# Published SCR touchdown seafloor-riser parameters

Seafloor-riser P-y parameters for the touchdown zone of a steel catenary riser
(SCR), and the seabed of a field test, from a public report (#7289). Load them
with `digitalmodel.data_systems.engineering_databases.load_scr_touchdown_soil`;
evaluate the backbone bearing factor with
`digitalmodel.data_systems.scr_cases.touchdown_bearing_factor`.

| Row | Kind | Values |
|---|---|---|
| `aubeny-2006-theoretical-smooth` | theoretical backbone | a = 4.97, b = 0.23 (h/D < 0.5); cap 6.73 - 2.33 (w/D - 1) to w/D = 2, then 4.40 |
| `aubeny-2006-theoretical-rough` | theoretical backbone | a = 6.73, b = 0.29 (h/D < 0.5); cap 7.74 - 1.22 (w/D - 1) to w/D = 2.75, then 5.60 |
| `aubeny-2006-dunlap-1990-measured` | measured P-y | a = 6.70, b = 0.254, ko/c = 660, omega = 0.433, phi = 0.203, psi = 0.661 |
| `aubeny-2006-stride-field-test-seabed` | field-test seabed | high plasticity clay, su 73 psf (3.495 kPa, estimated), sensitivity 3.3; 6-5/8 in riser, 360 ft |

Table 1. Rows in `data.json`. The bearing factor is
`Np = F / (c_h D) = a (h/D)^b` (Eq. 4), with `c_h` the undrained shear
strength at the trench base, capped by the trench-width relations (Eqs. 5 to
8).

Source: C. P. Aubeny, G. Biscontin and J. Zhang, *Seafloor Interaction with
Steel Catenary Risers*, final project report, Texas A&M University for the US
Minerals Management Service, MMS project 510, September 2006, BSEE Technical
Assessment Program file `510aa.pdf` (`sources.yml`): printed page 9 (Table 1,
Eqs. 4 to 8), page 18 (text), page 19 (Table 2) and page 20 (field test).

Findings from the values:

- Table 1 prints `h/D < 0.5` over both coefficient columns. The range of the
  second column (smooth a = 4.88, b = 0.21; rough a = 6.15, b = 0.15) is not
  established; the rows hold it as printed, and `touchdown_bearing_factor`
  refuses h/D of 0.5 and over.
- Over 0 < h/D < 0.5 the trench-width cap never governs: Eq. 4 reaches at most
  4.97 x 0.5^0.23 = 4.238 (smooth) and 6.73 x 0.5^0.29 = 5.504 (rough), below
  the lowest caps 4.40 and 5.60.
- The rough cap meets its plateau at w/D = 2.75 within the printed rounding
  (7.74 - 1.22 x 1.75 = 5.605 against 5.60).
- Table 2 gives b = 0.254 and the text on page 18 gives b = 0.253; the
  measured a and b lie between the smooth and rough values, as the report
  states.

Not established: the touchdown soil of a named field, a deep-trench
(h/D of 0.5 and over) backbone, the strength gradient k of the field-test
seabed, and the bounding-loop parameters for a seabed other than the basin
test. The field-test shear strength is the report's estimate.
