- hydrodynamics.extreme_value (#7413): `fit_gev`, `GEVFit`, `gev_return_level`,
  `iform_beta` and `iform_contour_hs_tp` raise ValueError for booleans, numeric
  text, masked entries, None, complex and time values instead of reading them as
  numbers; inputs are checked with `digitalmodel.common.validate`.
