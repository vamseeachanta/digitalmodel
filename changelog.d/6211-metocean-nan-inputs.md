- drilling_riser.postprocess.extremes, current_loads.profiles, wind_energy.atmosphere (#6211, #6213,
  #6214): `gumbel_quantile` raises ValueError naming `p` for a `p` outside (0, 1), NaN included;
  every current profile refuses a non-finite depth; `power_law` and `log_law` refuse a non-finite
  height or roughness length. Each returned NaN before.
- docs/registry/implementation-map.yaml (#6211): the `gumbel_quantile` body digest and the
  `drilling_riser/postprocess/extremes.py` file digest are refreshed, and `gumbel_fit` is recorded
  at line 122 instead of 117 (revision 6 of `docs/registry/implementation-map-families.md`).
