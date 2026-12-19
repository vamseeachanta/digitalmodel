- geotechnical.piles.axial_capacity (#5201): **breaking**, `wall_thickness_m` or
  `tip_condition` is required. An open-ended pile without a wall was taken as
  plugged, 1.33 times the API RP 2GEO (2011) Sec. 8.1.2 capacity on the issue
  case. `tip_condition` is "closed", "plugged" or "open_lower_bound", the last a
  lower bound for any wall thickness.
- geotechnical.pile_capacity.alpha_method_capacity and its multilayer form
  (#5201): the same inputs are required; both took every pile as plugged and did
  not say so. The `pile_axial_capacity` and `pile_capacity` workflows read them
  from the `pile` block, and the results carry `tip_condition`.
- The pile capacity atlas is rebuilt on the lower bound. 8 of its 625 points,
  short wide piles in strong clay, were up to 1.22 times too high.
