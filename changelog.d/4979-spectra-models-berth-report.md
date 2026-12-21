- hydrodynamics (#4979, HY-13, HY-14, HY-22): the wave spectrum generators
  refuse a negative or nonfinite Hs or Tp, and a JONSWAP gamma outside 1 to 7.
  Spectral moments and wave power refuse negative or nonfinite density and
  descending frequencies; a bin masked in either array is not checked.
  `VesselProperties`, `WaveParameters`, `EnvironmentalConditions` and
  `HydrodynamicMatrix` refuse NaN. `RAOData.get_rao` raises outside the
  tabulated frequencies instead of returning the edge value. The berth mooring
  report recomputes every stored status and checks the input digest before it
  prints a verdict.
