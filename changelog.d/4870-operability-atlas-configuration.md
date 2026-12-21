- drilling_riser: `screen_operability` returns the atlas configuration (water depth, length,
  tension, section) with every verdict and escalates when the caller's depth, tension or section
  differs from it; `screen_operability_direct` runs the exact static envelope at the case's own
  values (median 2.8 ms per point). Operability atlas rebuilt as `dd1501725780`: grid unchanged,
  fingerprint only (#4870).
