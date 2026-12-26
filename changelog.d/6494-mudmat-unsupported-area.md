- geotechnical.mudmat (#6494): `mudmat_bearing_capacity` takes
  `unsupported_area_fraction` in [0, 1), default 0, the share of the effective
  area A' taken as unsupported. The supported area (1 - fraction) * A' sets the
  vertical capacity, the cohesion term of the sliding resistance and the area
  in the inclination factors. `ABS_DATA_CENTER_BARGE_UNSUPPORTED_FRACTION`
  (0.20) is the ABS Requirements for Data Centers (October 2026) 2/22 value for
  a broad mat type support. `np.bool_` scalars are now refused by the other
  numeric inputs too. The mudmat atlas is rebuilt as `4caf7050e82a` with values
  equal to `78cf1ac5d0b9`, the atlas on main.
