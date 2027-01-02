# Hole and pocket clearances

Move the hole at least 3 mm farther from the bend in the first example.
In the second, increase the vertical corner radius by at least 0.5 mm or
use an end mill no larger than 2 mm that can reach the corner.

Screening result. Verify with a qualified engineer before use.

## Formed sheet

The [text-to-cad sheet rules, edition 2026-11-10, clause `sheet.hole_to_bend`](https://github.com/earthtojake/text-to-cad/blob/505e299a1bfe506a31c20a655f677c1bed951533/packages/cad/src/cad/_internal/dfm/sheet.py#L283-L286)
use the gap from the hole perimeter to the tangent where the bend starts.
Measuring from the hole centre or to the flat pattern bend centreline
would overstate the clearance.

In the [published bracket case](https://github.com/earthtojake/text-to-cad/blob/505e299a1bfe506a31c20a655f677c1bed951533/tests/python/packages/cad/test_dfm_sheet.py#L1217-L1229)
the tangent is at 40 mm and the 5 mm hole is centred at 34.5 mm.
The gap is 40 − 34.5 − 5/2 = 3 mm. For 3.000 mm stock the minimum is
2 × 3.000 = 6 mm, giving a margin of −3 mm. Moving the centre to
31.5 mm gives 6 mm and meets this limit.

## Milled pocket

The [text-to-cad CNC rules, edition 2026-11-19, clause `cnc.internal_corner_radius`](https://github.com/earthtojake/text-to-cad/blob/505e299a1bfe506a31c20a655f677c1bed951533/packages/cad/src/cad/_internal/dfm/cnc.py#L230-L235)
compare the internal vertical radius with half the smallest available cutter diameter.
The same tool constraint applies to a [sharp vertical corner](https://github.com/earthtojake/text-to-cad/blob/505e299a1bfe506a31c20a655f677c1bed951533/packages/cad/src/cad/_internal/dfm/cnc.py#L198-L206).
This screen excludes the pocket floor fillet.

For the [published four-corner pocket](https://github.com/earthtojake/text-to-cad/blob/505e299a1bfe506a31c20a655f677c1bed951533/tests/python/packages/cad/test_dfm_cnc_features.py#L394-L407)
the 3 mm and 6 mm cutters give a minimum radius of 3/2 = 1.5 mm.
Each 1 mm corner has a margin of −0.5 mm. With a 2 mm cutter the margin is zero.

## Reproduce the checks

```python
from digitalmodel.specialized.manufacturing.dfm_check import cad_feature_feasibility_check

hole = {"type": "hole", "diameter": 5, "thickness": 3, "bend_tangent_distance": 3}
corner = {"type": "pocket", "depth": 4, "corner_radius": 1, "tool_diameter": 3}
sheet = cad_feature_feasibility_check([hole], "sheet_metal")
pocket = cad_feature_feasibility_check([corner] * 4, "machining")
assert sheet["violations"][0]["margin_mm"] == -3
assert [v["margin_mm"] for v in pocket["violations"]] == [-0.5] * 4
```

Run `python -m pytest tests/specialized/manufacturing/test_dfm_check_8063.py`
in the project test environment. The tests compare these values exactly.
Both checks use supplied dimensions in mm. Any negative clearance margin
fails, with no allowance for CAD modelling tolerance. Omit both pocket
fields for a depth-only screen. Omit the tangent distance for a hole
without a bend check.

Shop applicability and cutter reach are assumed. Material response,
tool deflection and production capability are not established by these
geometric comparisons. The examples use the public software rules above.
No fabricator approval is implied.
