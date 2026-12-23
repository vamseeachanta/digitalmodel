- environmental_loading.ocimf (#5974): `OCIMFDatabase.get_coefficients` reads a
  port heading h (180-360 deg) from the starboard heading 360 - h with CYw, CMw,
  CYc and CMc negated, so port wind and current push the vessel to port. CXw and
  CXc keep their sign. A table that already covers headings above 180 deg is read
  directly without folding.
