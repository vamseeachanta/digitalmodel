# Unused workflow inputs · 20 December 2026

**105 of the 127 offline registry workflows accept a misspelled key without a message, and 30 have an engineering input leaf whose change leaves the result unchanged.**
16 of those 30 report a pass or fail result; after the dispositions below, 27 workflows (13 with a verdict) remain open. The list is in [unused-inputs-2026-12-20.csv](unused-inputs-2026-12-20.csv), with one row per changed or added input (issue #5415, job PRO-91).

## Method

`scripts/audits/unused_inputs.py` runs each offline row of `docs/registry/workflows.yaml` with its example input through the in-process engine. Writes go only to a temporary directory. The script then makes one change per run:

- it adds `zz_misspelled_key` at the top level and inside each top-level section;
- it changes each numeric or Boolean leaf (an integer by +1, a float to 1.37 x + 0.1, a Boolean to its opposite).

The result is everything the engine derives: the leaves of the returned configuration that the input did not hold, plus the files it writes. Input echoes, temporary paths and run clocks are removed before comparison. Two baseline runs must agree before any change is judged. The `effect` column is from main at fa091a01, before the corrections below; `status` records the disposition.

```bash
uv run --python 3.12 --no-sources --extra test python scripts/audits/unused_inputs.py --workers 4
```

## Limits

- "No effect" holds for the example input only. A leaf can matter elsewhere: the pile wall thickness is used, but the plugged tip governs in the example.
- A message beside the result is not detected by the comparison. The DNV-OS-F201 pressures, for example, are already listed as not evaluated (#3280 C03). Each "no effect" row therefore needs a reading of the code before it is corrected or marked harmless.
- Misspelled keys were added at the top level and one level down, not deeper.
- 22 workflows did not produce a reproducible baseline in this container (missing data files, a citation fixture, licensed tools); they are listed as `not run`.
- Standalone workflows and those that need a licence (8 rows) are not covered.

## Status

| Status | Rows |
|---|---:|
| used (the change altered the result) | 1,124 |
| refused with a message | 181 |
| harmless, with the reason | 43 |
| fixed in this pull request | 7 |
| reported beside the result already | 3 |
| open | 452 |
| not run | 22 |

**Corrected:** `mooring-design-mbl`. An unknown key in `mooring_mbl_design`, in its `design` block or in a segment is refused with the allowed names. The design inputs the MBL check does not read (water depth, fairlead depth, target pretension and segment lengths) are named in `inputs_not_used` beside the result.

**Open, pass or fail results first:** `dnv-os-f201-riser` (SMTS), `free-span-f105` (seabed gap, submerged weight, KC), `jacket-member-joint-checks` (brace wall and gap of a T joint), `riser-fatigue` (outer diameter), `viv-parametric-screening` (effective tension; the +0.1 N change may be too small to show), `naval-arch-maneuvering-envelope`, `propeller-rudder-interaction`, `pipeline-lateral-buckling`, `pipeline-upheaval-buckling`, `elastic-buckling`, `ffs-campaign-demo`, `artificial-lift-field-health` and `von-mises`. Then the 14 workflows without a verdict. The silently accepted misspelled keys in 105 workflows are open too. The engine cannot tell an unknown top-level key from one that a workflow reads, so each workflow router has to declare its keys, as `mooring-design-mbl` now does.
