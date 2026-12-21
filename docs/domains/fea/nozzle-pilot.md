# Synthetic nozzle utilization pilot

The synthetic section reaches the illustrative 100 MPa limit at λ = 2.
**Standard-size design utilization is not established.** The pilot has no
reviewed dimensions, native multi-load responses, reviewed classification
or numerical uncertainty bound.

[Mesh machine plan, section 3, step 10](https://github.com/vamseeachanta/digitalmodel/pull/5585)
supplies the synthetic geometry, stresses and limit. For OD 100 mm and
nominal wall 5.000 mm, nominal ID is 100 − 2 × 5.000 = 90 mm. The assumed
mill deduction is 0.000 mm and corrosion allowance is 1.000 mm. The design
wall is 5.000 − 0.000 − 1.000 = 4.000 mm. Remaining ID is **not established**
because the corrosion side is unspecified.

The collection manifest pairs carbon steel NPS 2, 4 and 6 with schedules
40 and 80. All six targets await source and edition selection, public
dimension provenance and independent review. The synthetic section has
no NPS or schedule. A reviewed dimension alone cannot qualify a design curve.

The fixed pressure term contributes 20 MPa in the x direction. The load
term adds 40λ MPa in the same frame. All other tensor components are zero.
For this uniaxial case, U = |20 + 40λ| / 100 and the stress margin is
100 − |20 + 40λ| MPa. The pilot restricts λ to the hand-check interval
[0, 2]. The independent cancellation check combines +40 and −40 MPa
to give zero stress before computing von Mises.

Run from the repository root with Python 3.12 and the project environment.

```sh
python -m examples.fea.nozzle_pilot "$TMPDIR/nozzle-pilot"
python -m pytest tests/structural/mesh_machine/test_nozzle_pilot.py
```

The command generates `pilot.csv`, `pilot.json` and `pilot.svg` from the same
three points. JSON includes the collection manifest and qualification gaps.
No native solver data enter the hand check.
