# HT-05: GPU cold plate, 700 W, grid study not finished

**Answer.** HT-05 has no result yet. The case builder and inputs are ready, but the fine grid stopped at iteration 3 465 of 4 000, so the grid uncertainty on resistance (limit 2 %) is not established.

| Grid | Cells | State |
|---|---:|---|
| Coarse | 240 180 | Finished; pressure drop 17 % below Shah and London (limit 5 %) |
| Medium | 809 490 | Finished, not evaluated here |
| Fine | 2 634 840 | Stopped before the end |

Table 1. State of the runs on 18 December 2026.

Case matrix entry: HT-05 in the [programme](../../cfd-programme-2026-12.md), Section 7. Inputs: [case.yaml](case.yaml).

On the fine grid the die edge falls in the middle of a cell, so the half die is 15.533 mm wide instead of 15.500 mm (0.2 %). The coarse and medium grids follow the edge exactly.

To finish, run the fine grid again and evaluate all three:

```sh
alias py='uv run --no-project --python 3.12 --with numpy --with matplotlib --with pyyaml python'
py scripts/cfd/heat_transfer/ht05_cold_plate.py run --grid fine
py scripts/cfd/heat_transfer/ht05_cold_plate.py reduce
```
