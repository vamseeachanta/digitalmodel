# Uniform pressure on a plate

The synthetic square in [the mesh machine plan](https://github.com/vamseeachanta/digitalmodel/pull/5585)
carries **1000 N** through its centroid. Section 3, step 1 supplies the hand
check. Step 5 supplies the support, design thickness and elastic properties.

```python
from digitalmodel.fea.mesh_machine.schema import PlateCase

case = PlateCase(
    length={"value": 1, "unit": "m"},
    width={"value": 1000, "unit": "mm"},
    design_thickness={"value": 10.000, "unit": "mm"},
    youngs_modulus={"value": 200, "unit": "GPa"},
    poissons_ratio=0.3,
    support="simply_supported",
    pressure={"value": 1, "unit": "kPa"},
)
print(case.resultant_n, case.classification_status, case.code_status)
```

One metre is 1000 mm. A pressure of 1 kPa is 0.001 MPa, or 0.001 N/mm².
The force is 0.001 × 1000 × 1000 = 1000 N along the positive plate normal.
Reversing the pressure reverses the force. The fingerprint includes the units
as entered, so changing a declaration changes the input record.

An allowable needs provenance. A classification needs a category, load
origin, rationale and review reference. Without that record, classification
requires review. Any supplied standard basis remains **to verify**. Code
acceptance is **not established** because no failure modes have been assessed.

Run `python -m pytest tests/structural/mesh_machine/test_schema.py` to repeat
the hand check and input validation.
