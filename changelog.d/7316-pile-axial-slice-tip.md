- geotechnical.pile_axial_cases (#7316, after-merge read of #7332): every shaft slice
  now takes the friction at its own mid-depth and the end bearing is evaluated
  separately at the tip depth; before, the last slice used the tip stress over its
  whole thickness, so slice_m = L doubled a linear sand shaft. `slice_m` is bounded by
  a tenth of the shortest penetration. Dense sand, D 1 m, L 20 m, 1 m slices: shaft
  2897.491 kN becomes 2890.265 kN (the Eq. 21 integral). `expand_cases` and
  `evaluate_case` check their inputs with `digitalmodel.common.validate`, accept NumPy
  integer ranges and refuse duplicate case IDs. Clay layers have at least ten
  slices each. A tip on a decimal layer boundary keeps the upper layer's bearing.
  CPT cases recheck wall thickness, tip basis and slice length before evaluation.
