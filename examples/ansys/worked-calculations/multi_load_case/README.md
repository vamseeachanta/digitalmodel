# Multi load case batch study

Four cases are defined in `load_cases.yml` (operating, hydrotest, shutdown,
emergency). `run.py` reads them with `BatchRunner.parse_load_cases_yaml`, writes
one APDL deck per case under `output/cases/`, and writes `output/comparison.md`.

**No FEA was run. The table holds closed-form stresses only.** Inputs are
synthetic: 1500 mm ID, 60 mm wall, 3 mm corrosion allowance, assumed allowable
138 MPa, assumed yield 260 MPa.

Columns: Lame hoop stress at the bore, closed-end axial stress, and the UG-27
form stress P (R + 0.6 t_c) / t_c with t_c = wall minus allowance, compared
with the allowable (yield / 1.5 for the hydrotest, as the deck generator does).

Hand check for Operating (8 MPa): Lame hoop = 8 x (810^2 + 750^2) / (810^2 - 750^2) = 104.15 MPa;
axial = 8 x 750^2 / (810^2 - 750^2) = 48.08 MPa; UG-27 form = 8 x 784.2 / 57 = 110.06 MPa.

Reading the table: the emergency case (11 MPa) exceeds the assumed allowable
(ratio 1.10) because it is above the 10.03 MPa MAWP of this wall. The hydrotest
ratio is just above 1.0 against yield / 1.5. Whether such cases are acceptable
depends on code rules this example does not apply. Thermal stress is only in the
decks, not in the table. The hydrotest entry in the YAML holds the design
pressure; the run applies the 1.3 factor.
