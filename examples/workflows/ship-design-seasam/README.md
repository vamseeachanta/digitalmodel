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
either file, and nodes 3 and 4 have no coordinates; it is reported
`NOT_EVALUATED` (reason: nodal coordinates incomplete), with no damage.

## Element identity

A trace is formed only when the element has one row in every state, with the
same shell surface (the `Shell surface` line of the file header, for example
`Lower`), the same superelement and the same 12 nodal coordinates, all present
and finite. The Upper and Lower faces of a shell element are two locations;
exactly one `Shell surface` line naming `Upper` or `Lower` is required.
A missing, ambiguous or different location gives `NOT_EVALUATED` with the reason. The element
number alone does not fix the material location. A file without the
`Superelement` column or any coordinate column stops the run, as do two fatigue
states with the same label and a row whose element number is not a whole
number written in digits (`1300.0` reads as 1300; fractions, exponents, `inf`
and text stop the run). Element numbers are matched exactly, as integers, and
the superelement as its exact text (`12`, `12.0` and `1_2` are three
superelements); a superelement of `N/A`, `nan` or `inf` counts as missing.
Coordinates are compared as exact decimal values, not as binary floats:
`301.9`, `301.90` and `3.019e2` match, `301.90000000000001` does not. A
coordinate that is not a plain decimal number in ASCII digits (`30_1.9`, hex,
`nan`) counts as missing. With `data: All`, every element found in any state is
reported. All four P1 values in each state must be finite and retain their
decimal value when converted to a float and back to text. A missing or
unrepresentable stress gives `NOT_EVALUATED` for `mean`, `min` and `max`.

The two restored files do not pass this check. Element 1300 in
`seasam_test/MinDraft` has nodes at Z = 17.3 to 18.25; in `seasam_test/MaxDraft`
it has nodes at Z = 4.55342 to 4.95. The tests keep that pair as the mismatch
case. The example input uses `seasam_test/MaxDraft-matched` instead: a
constructed file holding the MaxDraft P1 values on the MinDraft geometry (its
first line says so). It is test data, not a SESAM export.

## Provenance

The stress fixtures were restored from history (#785), byte for byte. Git blob
ids:

| File | Blob |
|---|---|
| `seasam_test/MinDraft/SigXX-Lower_P1.txt` | `7b25e802f3bf90f5eff39e0d9e58df54473d91e7` |
| `seasam_test/MaxDraft/SigXX-Lower_P1.txt` | `ce109f595a50a2764efb660d50af086bda740543` |
| `fatigue_data.csv` (source of the one row kept) | `19f34f54957221ce1d779ad725e904cfcf871941` |
| `input.yml` (before the edits below) | `c75cbf47f24b59e8f563044161ee4da57f6c19d0` |

Table: restored files and their blob ids.

`fatigue_data.csv` holds one row of that blob, the only row the workflow uses,
relabelled `LEGACY-TEST archive D-Mod In Air` (archive label `ABS 2018 D-Mod In
Air`). The other rows were unused by the workflow and were dropped. Some of
their citations are demonstrably wrong: 101 rows (74 DnV, 25 BP, 2 API) cite
API RP 2A-LRFD "Second Edition, Apr 1994", which is not the source of a DnV
or BP curve, and API's 2023 publications catalog dates edition 2 to August
2019; a DnV 2010 row cites an April 2008 edition. The other citations were
not checked; some match published edition dates, and two DOE rows have none.

`input.yml` changes: the fixture paths point here, the MaxDraft states use the
matched file, `fatigue_data` names the one-row table, and `stress_unit: Pa` is
stated.

## Units

The S-N table is in MPa. The Xtract files state no stress unit, and the
coordinates (for example X = 301.9) establish neither the length nor the force
unit. `stress_unit: Pa` is therefore an assumption, not a reading of the files.
`stress_unit` (`Pa` or `MPa`) is required; without it the run stops. Stresses
keep full precision until they are in MPa, so the same stresses given in MPa
give the same damage.

Before #785 the workflow stopped before any damage (it called a missing method).
Had the Pa values reached the MPa curve unscaled, the 6,726,050 range would fall
on the m = 2.4 branch: 500 x 6726050^2.4 / 3.51e10 = 3.4697e8, a factor of
about 3.47e15 over the scaled result.

## Limits

- The S-N row is a legacy archive row, not a published curve. Its constants are
  m = 2.4 with A = 3.51e10 up to 10^4 cycles, then m = 3 with A = 10^12.1817
  (1.5195e12, MPa) with no further knee. Here N is about 5.0e9, so the row's
  m = 3 tail applies; a curve whose slope changes at 10^7 cycles would give a
  different damage. The damage above is a check of the workflow, not a design
  value.
- In the `fast_optimum` path the `thickness` and `wave_damage` settings are read
  but not applied: no thickness correction and no ABS combination with wave
  damage. The "combined" files hold LCF damage only.
- A two-state trace (Min, Max) is one half cycle. Fewer than two states, or a
  negative, NaN or infinite `n_traces`, stop the run. A stress trace given
  directly to the rainflow counter must hold finite real numbers (complex is
  refused). Integer traces, NumPy or Python, are counted as exact integers; a
  sample given as a 0-D NumPy array is read as its scalar, and an array with a
  dimension is refused. In a trace mixed with floats, an integer with no exact
  float (such as 2^53 + 1) is refused; one with an exact float (such as
  2^53 + 2) is counted. Damage requires at least two samples per trace.
  A reversal lost to underflow, a nonfinite range or mean, or an
  unrepresentable fatigue life or damage stops the calculation.
- The hand check uses the Miner sum. The published implementations in
  pyLife 2.3.1 (`WoehlerCurve.basquin_cycles` and `Fatigue.damage`) give the
  same life and damage for the stated range and cycle count. The residual
  half-cycle convention agrees with rainflow 3.3.0 (ASTM E1049-85, §5.4.4).
  The units and curve coefficients have no independent validation.
