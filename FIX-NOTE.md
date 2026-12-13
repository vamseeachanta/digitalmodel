- The 50 m pipeline now returns one anode carrying 0.1 A.
- The pipeline CP tests compare installed current capacity with the demand passed to `anode_spacing`.
- Both new tests passed. The full cathodic protection suite rose from 2,945 to 2,947 passes.

| Fix | File | Change | Evidence (file:line) |
| --- | --- | --- | --- |
| Minimum pitch | `src/digitalmodel/cathodic_protection/pipeline_cp.py` | Apply the minimum-pitch check only when the count is two or more. | `src/digitalmodel/cathodic_protection/pipeline_cp.py:218`, `tests/cathodic_protection/test_pipeline_cp.py:145` |
| Current capacity | `tests/cathodic_protection/test_pipeline_cp.py` | Use the demand and output inputs in the capacity assertion. Add a case where 2.87 A requires six 0.5 A anodes. | `tests/cathodic_protection/test_pipeline_cp.py:134`, `tests/cathodic_protection/test_pipeline_cp.py:140` |

The original source already returned six anodes in the demand case. A test-only negative control substituted the four anodes required by pitch alone. Their 2 A capacity fell below 2.87 A and the assertion failed (`.tmp/logs/fix2-before.txt:22`).

## Options considered and rejected

| Approach | Reason | Evidence (file:line) |
| --- | --- | --- |
| Use only the maximum-pitch case to test current capacity. | One anode supplies its full 1 A demand. Every positive count passes the capacity assertion. | `tests/cathodic_protection/test_pipeline_cp.py:129` |

## Not in this round

- The uncited 100 m and 2,000 m spacing defaults.
- `calculate_anode_spacing` reporting `max_spacing_m`.
- The pitch reported when current demand is zero.

## Files changed

- `src/digitalmodel/cathodic_protection/pipeline_cp.py`
- `tests/cathodic_protection/test_pipeline_cp.py`
- `FIX-NOTE.md`

| Suite run | Passed | Failed | Skipped | Expected failures | Evidence |
| --- | ---: | ---: | ---: | ---: | --- |
| Baseline | 2,945 | 0 | 8 | 1 | `.tmp/logs/baseline.txt` |
| Final | 2,947 | 0 | 8 | 1 | `.tmp/logs/final.txt` |
