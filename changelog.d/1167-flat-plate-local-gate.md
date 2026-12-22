- solvers.openfoam flat plate (#1167): the solve test asserts local Cf(x) and
  delta99(x) within 5% of Blasius at all 187 developed stations, scaled by the
  local edge velocity (v2606: Cf max 1.45%, delta99 max 3.09%); the reader
  keeps an existing `fp.foam` marker.
