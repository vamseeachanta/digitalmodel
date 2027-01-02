- environmental_loading.ocimf (#7974): `OCIMFDatabase` checks port coverage
  per interval: each gap among 180 deg, the port headings and 360 deg may not
  be wider than the narrowest 0-180 deg step overlapping its mirror, so an
  uneven table (0-60 and 180 deg plus one 270 deg row) now raises
  `ValueError` instead of reading 270-360 deg more coarsely than its starboard
  samples. Table headings outside 0-360 deg (the -180 to 180 convention)
  raise `ValueError`. A table with port data and 360 rows but no 0 rows reads
  heading 0 from its 360 rows. A half table with 360 closure rows at only some
  displacements names that cause in its error. `get_coefficients` reports
  `heading` 0.0, not 360.0, for a tiny negative heading such as -1e-20.
