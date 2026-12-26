# Ship low-cycle fatigue from SESAM Xtract stresses (`ship-design-seasam`)

`uv run python -m digitalmodel examples/workflows/ship-design-seasam/input.yml`
runs `ShipFatigueAnalysis.router` (`basename: ship_design`) end to end. It
reads six fatigue states (Min, Max, Min, Max, Min, Max draft) from two reduced
SESAM Xtract files, takes the nodal mean of P1 for each element, rainflow-counts
the six-point trace and sums Miner damage on the named S-N curve, times
`n_traces`. It writes `results/input_stress_output.csv`,
`results/input_combined_fatigue.csv` and
`results/input_combined_fatigue_summary.csv`.

## Result

Element 1300: LCF damage 1.001e-07 (200 traces of 2.5 cycles of a 6.726 MPa
range on the m = 3 branch). The test
`tests/specialized/ship_design/test_ship_design_seasam_combined_fatigue_by_file.py`
checks it against that hand calculation. Element 1488 has no P1 value (N/A) in
either file and is reported `NOT_EVALUATED`, with no damage.

## Provenance

The files were restored from history (#785); the stress fixtures are byte for
byte. Git blob ids:

| File | Blob |
|---|---|
| `seasam_test/MinDraft/SigXX-Lower_P1.txt` | `7b25e802f3bf90f5eff39e0d9e58df54473d91e7` |
| `seasam_test/MaxDraft/SigXX-Lower_P1.txt` | `ce109f595a50a2764efb660d50af086bda740543` |
| `fatigue_data.csv` | `19f34f54957221ce1d779ad725e904cfcf871941` |
| `input.yml` (before the edits below) | `c75cbf47f24b59e8f563044161ee4da57f6c19d0` |

Table: restored files and their blob ids.

`fatigue_data.csv` is that blob less three titanium rows (172 to 174) whose
source names are on the repository's public-name deny list; the workflow does not
use them.

`input.yml` changes: the fixture paths point here, `fatigue_data` names the
restored table, and `stress_unit: Pa` is stated.

## Units

SESAM writes stresses in the model's units. The fixtures' coordinates are in m
(x = 301.9), so P1 is read as Pa. The S-N table is in MPa. `stress_unit`
(`Pa` or `MPa`) is required; without it the run stops. Before #785 the Pa values
went to the MPa curve unscaled, which overstates damage by 10^18 on an m = 3
branch.

## Limits

- The S-N table is the legacy archive table. Its `ABS 2018 D-Mod In Air` row
  carries no reference. Its constants (m = 2.4 below 10^4 cycles, then m = 3
  with A = 1.5195e12 in MPa) are not established against an ABS document, so
  the damage above is a check of the workflow, not a design value.
- In the `fast_optimum` path the `thickness` and `wave_damage` settings are read
  but not applied: no thickness correction and no ABS combination with wave
  damage. The "combined" files hold LCF damage only.
- Comparator class: closed-form hand calculation of the same Miner sum. No
  independent solver or measured result exists for these fixtures.
