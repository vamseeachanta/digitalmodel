- Workflow inputs without effect (#5415, PRO-91): `scripts/audits/unused_inputs.py`
  runs every offline registry workflow with its example input, a misspelled key
  and each input leaf changed in turn; the list is
  `docs/audits/unused-inputs-2026-12-20.csv`. `mooring-design-mbl` now refuses an
  unknown key in `mooring_mbl_design`, its `design` block or a segment, and names
  the design inputs the MBL check does not read in `inputs_not_used`.
