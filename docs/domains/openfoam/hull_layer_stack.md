# Absolute hull layer stacks against the outer cell (#2032)

`digitalmodel.solvers.openfoam.hull_layer_stack` reports what an absolute
snappyHexMesh layer spec requests, measured against the undistorted cell
outside the stack. It does not predict layer coverage and carries no pass/fail
limit.

- `absolute_layer_stack(t1, r, n)`: final layer `t1 r^(n-1)` and stack
  `t1 (r^n - 1)/(r - 1)` (`n t1` when `r = 1`), in metres.
- `stack_against_cell(stack, h)`: `h/t1`, `h/final` and `stack/h`.
- `level_for_cell_to_final_ratio(h0, stack, limit)`: lowest level `L` with
  `h0 / 2^L` at most `limit` final layers (a value within rel_tol 1e-9 of the
  limit counts as meeting it). The caller states the limit.

## The #2032 case

Spec: 8 layers, `expansionRatio 1.2`, `firstLayerThickness 6.385e-3` m, so the
final layer is 0.0229 m and the stack is 0.1053 m. The hull row is the
level-0 hull of the #2032 runs; main now sets hull refinement to `(1, 1)`
under #2033.

| patch | level | cell (m) | cell : first | cell : final | stack : cell | coverage |
|---|---|---|---|---|---|---|
| boss | 3 | 0.041 | 6.4 | 1.8 | 2.57 | 69.8 % |
| rudder | 2 | 0.082 | 12.8 | 3.6 | 1.28 | 84.7 % |
| hull | 0 | 0.328 | 51.4 | 14.3 | 0.32 | 21.3 % |

Ratios from the functions above; coverage as reported in the issue.

The first layer is identical on all three patches. What differs is the jump
from the last layer to the cell outside it: 1.8 and 3.6 where layers grew,
14.3 on the hull. The relative spec that reached 94.3 % ties the final layer to
that outer cell (`finalLayerThickness 0.7`, relative to the undistorted cell
outside the layer, per the OpenFOAM comment in
`templates/hull_resistance/system/snappyHexMeshDict`), so its jump is
1/0.7 = 1.43 at any cell size. This is consistent with the three patches but is
not yet established by a controlled mesh run; a run that varies only the hull
cell size is the missing evidence.

## Sizing route 1

Matching the rudder's 0.082 m in-plane spacing from 0.328 m takes two
extra `topoSet` + `refineMesh` stages around the hull (stages seven and
eight). This assumes the level-0 hull in #2032. For the sizing function,
use the unrounded rudder ratio `0.082 / stack.final_layer_thickness` as
the limit. The table rounds the ratios for display.

Each stage runs `refineMesh` once (`runner.py`, one call per
`topoSetDict.<i>`), and `templates/hull_resistance/system/refineMeshDict`
selects only `tan1 tan2`, that is x and y. So one pass halves the in-plane
size once:

| extra passes | in-plane cell (m) | in-plane cell : final |
|---|---|---|
| 0 | 0.328 | 14.34 |
| 1 | 0.164 | 7.17 |
| 2 | 0.082 | 3.58 |

Both passes leave the vertical spacing set by `blockMesh` unchanged.
For a flat bottom with a vertical normal, use the local vertical spacing
as the outer cell size. In a double-body case, `double_body_divisions`
in `hull_double_body_domain.py` sets the near-field vertical count
independently of the in-plane counts. The flat-bottom cell-to-final-layer
ratio therefore stays the same through both passes.

## Continual improvement

Route 1 remains untested. A controlled mesh run should hold the layer
specification fixed, report flat-bottom coverage separately and check
whether hull coverage exceeds 80 % at a stated y+.
