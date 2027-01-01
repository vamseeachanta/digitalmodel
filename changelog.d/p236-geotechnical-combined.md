- geotechnical (one change for #6087, #6171, #6690, #6704, #6904, #7931, #8270,
  #8577, #8754, #9131, #9200, #9431 and #9652): mudmat drained dc = 1 + 0.4 k
  for every friction angle (Brinch Hansen 1970, source assumed), an
  `unsupported_area_fraction` input (ABS data-centre barge 2/22, assumed) and
  every mudmat input checked through `digitalmodel.common.validate`; drained
  sliding limited by soil friction; unplugged piles carry inner-wall friction
  on the t-z springs and only the annulus on the Q-z spring; `skin_friction_clay`
  takes a set `alpha`; `soft_clay_py(api_xr_minimum=False)` drops the API 2.5 D
  floor on XR; NumPy fixed-width integers no longer wrap in `end_bearing_clay`;
  PISA Dunkirk springs refuse density and L/D outside the calibration; clean
  sand with (N1)60cs >= 30 is excluded from liquefaction triggering; layered pile
  and liquefaction inputs are refused naming the layer. The sand t-z peak stays
  at 0.1 in (2.54 mm): this is the older linear API RP 2A-WSD 21st edition
  curve, not the nonlinear API RP 2GEO (2011) sand curve, which is not built.
