- Input sweep (#5364, PRO-70: geotechnical, field_development, tug, cad and motion_forecast). 33 functions refuse a NaN or a negative input where it has no physical meaning, and name the input and its range:
  - CAD part volumes;
  - concept selection, rig capability, the water-column figure and three-phase voltage drop;
  - soil property at depth, liquefaction stress ratios, mudmat unit weight, alpha-method and clay end-bearing pile capacity;
  - JONSWAP spectra, forecast synthesis, directional spread and wavenumber;
  - tug escort force, the NOx limit, girting, the heeling arm and towline speed amplification.

  Signed values, dimensions that enter squared and inputs a function does not use are marked harmless with a reason. So are the by-design cases: a time before first production, a non-positive mudmat cohesion, a signed bridle rise and a `None` distance to infrastructure. Valid results are unchanged.
