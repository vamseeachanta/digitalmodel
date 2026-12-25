- environmental_loading.ocimf (#5974): for a coefficient table with no port
  samples (0-180 deg, optionally with a 360 row identical to the 0 row),
  `OCIMFDatabase.get_coefficients` reads a heading h above 180 deg at 360 - h
  with CYw, CMw, CYc and CMc negated; CXw and CXc keep their sign. The rule is
  relative to the table's own heading and +y convention and assumes a hull
  symmetric about its centreline. A table with any sample between 180 and
  360 deg is read directly; when it has 0-degree rows and no 360-degree row, its
  0-degree rows also serve as 360-degree rows, so headings past the last port heading interpolate
  toward 0 deg. A 360 row that differs from the 0 row with no other port
  sample raises `ValueError`, as do port samples at some displacements
  only (checked per displacement, whatever the `vessel_type` field holds). Callers that negated CY/CM themselves for such headings must remove
  that correction. Full 0-360 tables were previously folded to 360 - h, so
  their port rows were ignored; they now take effect, and workarounds for the
  old fold must be removed. `OCIMFCoefficients.heading` is now
  the wrapped requested heading and the new `table_heading` is the lookup angle
  after clamping to the table's heading range.
  `calculate_total_forces` reports wind coefficients at the wind heading and
  current coefficients at the current heading (`wind_coefficients`,
  `current_coefficients` added).
