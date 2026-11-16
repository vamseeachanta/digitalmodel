# Fractional-inch rigging table sizes

The helper lives at `src/digitalmodel/specialized/rigging/fractional_inch.py`, beside the shackle and sling table readers in `rigging_components.py`. Those readers coerce numeric cells but provide no equivalent fractional-inch conversion.

## Workbook map — anchor shackle size table

Sheets: 1. External links: 0. VBA archive present: False.

| Sheet | Formula cells | Cached values present | Results / constant dependencies |
| --- | ---: | ---: | --- |
| Sheet1 | 4 | 4 | A2, A4, A5, A6; fractional-inch literals, with size_in label at A1 |

Defined names: none.

## Inputs and method

Input is a numerator in inches and a positive integer dimensionless denominator; output is decimal inches. The size_in label at Sheet1!A1 supplies the unit. The four formulas divide literal numerators by denominators; other table columns are constants. No engineering standard or clause is cited or inferred. The frozen input dataclass and pure function need no runtime Excel dependency.

## Verification

`test_fractional_inch.py` contains 16 cases: four committed-fixture checks, four direct-workbook checks, one formula inventory check, and seven invalid-input checks. Every formula is compared with exact rational arithmetic and its cached result using relative tolerance 1e-9 and absolute tolerance 1e-12. Direct-workbook cases compare live extraction with the fixture and skip only when the source workbook is absent. Fixture cases run independently of workbook availability.

The shared `tests/workbook_evidence.py` extractor reads formulas and caches separately without saving source workbooks. It writes slope evidence beside the slope tests and shackle evidence into this folder's `fixtures/anchor_shackle_sizes.json`. See `COVERAGE.md` for the formula accounting.

From the job folder, run:

```sh
./.venv/bin/python -m pytest repo/tests/specialized/rigging/fractional_inch
./.venv/bin/python repo/tests/workbook_evidence.py
```

```python
from digitalmodel.specialized.rigging.fractional_inch import (
    FractionalInchDimension, decimal_inches,
)

size_in = decimal_inches(FractionalInchDimension(3, 16))
```
