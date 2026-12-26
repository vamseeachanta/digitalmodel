- environmental_loading.ocimf (#5974): for a coefficient table with no port
  samples (0-180 deg, optionally with a 360 row identical to the 0 row),
  `OCIMFDatabase.get_coefficients` reads a heading h above 180 deg at 360 - h
  with CYw, CMw, CYc and CMc negated; CXw and CXc keep their sign. The rule is
  relative to the table's own heading and +y convention and assumes a hull
  symmetric about its centreline. A table with port samples spanning the
  180-360 deg arc at every displacement (no gap among 180, its port headings
  and 360 wider than its largest 0-180 deg step) is read directly; a table
  with only part of the port arc raises `ValueError` ("partial port
  coverage"), and the heading and displacement columns must be finite. When it has 0-degree rows and no 360-degree row, its
  0-degree rows also serve as 360-degree rows, so headings past the last port heading interpolate
  toward 0 deg. A 360 row that differs from the 0 row with no other port
  sample raises `ValueError`, as do port samples at some displacements
  only (checked per displacement, whatever the `vessel_type` field holds). Callers that negated CY/CM themselves for such headings must remove
  that correction. Full 0-360 tables were previously folded to 360 - h, so
  their port rows were ignored; they now take effect, and workarounds for the
  old fold must be removed. `OCIMFCoefficients.heading` is now
  the wrapped requested heading and the new `table_heading` is the lookup angle
  after clamping to the table's heading range; this changes a value #7849
  pinned: `get_coefficients(-45, ...)` now reports `heading` 315 (with
  `table_heading` 45) instead of 45. The heading and displacement checks of
  #7849 run before the port-heading logic. `coefficients` keeps #7849's
  meaning (the wind-heading lookup); current coefficients are read from
  `current_coefficients`.
