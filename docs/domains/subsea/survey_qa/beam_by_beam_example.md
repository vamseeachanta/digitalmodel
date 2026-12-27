# Beam-by-beam survey QA lines

The package now exports the functions that start a synthetic patch test from
soundings: noise-free roll and yaw lines return the injected 0.5° and 1.5°,
slope matching keeps all three depths from 20 m to 22 m and gives a latency
of 0.08 s, and the gridded overlap passes the Special Order reference by
about 0.092 m. The geometry, sign conventions and limits are those of the
[worked example](patch_test_example.md); this page does not repeat them.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| 1 | 2026-12-27 | Add the beam-by-beam lines, slope-profile matching and gridded overlap, now exported by the package (#2955). Kept off the worked-example page so the survey_qa module report, which binds that page, keeps its reviewed revision on main. |

## Beam-by-beam lines

The coupled [worked example](patch_test_example.md) starts from matched
targets. The functions below start one step earlier, from soundings. `flat_roll_line` and `estimate_roll_from_lines`
average each beam over its pings, then reuse the roll fit. `feature_yaw_line`
and `estimate_yaw_from_lines` find a shoal in the strongest beam of two
same-heading lines, then reuse the yaw inverse. `slope_samples` matches the
fast, slow and reciprocal slope profiles in depth into the `SlopeSample` rows
of `calibrate`. `grid_overlap` bins two corrected lines into square cells and
compares each shared cell's mean-depth difference with the depth reference of
the selected order.

```python
from math import hypot, isclose
from digitalmodel.subsea.survey_qa import (
    estimate_latency, estimate_roll_from_lines, estimate_yaw_from_lines,
    feature_yaw_line, flat_roll_line, grid_overlap, slope_samples,
)

beams = (-10, -5, 0, 5, 10)
roll = estimate_roll_from_lines(flat_roll_line(20, 0.5, 1, beams, 3),
                                flat_roll_line(20, 0.5, -1, beams, 3))
assert isclose(roll, 0.5, rel_tol=1e-9)

pings = [0.1 * k for k in range(-150, 151)]
fans = [0.5 * k for k in range(-40, 41)]
lines = [feature_yaw_line(20, 1.5, 1, y, pings, fans, feature_x_m=0, feature_y_m=0,
                          height_m=1, radius_m=1) for y in (-15, 15)]
assert isclose(estimate_yaw_from_lines(*lines), 1.5, rel_tol=1e-9)

x, z = [0, 4, 8], [20, 21, 22]
rows = slope_samples((x, z), ([v - 0.32 for v in x], z), ([v - 0.7 for v in x], z))
assert len(rows) == 3
assert isclose(estimate_latency(rows[1].fast_x_m - rows[1].slow_x_m,
                                first_speed_m_s=6, second_speed_m_s=2), 0.08)
assert isclose(rows[1].fast_x_m - rows[1].reverse_x_m, 0.7)

first = ([0, 0.5, 1.5], [0, 0, 0], [20, 20.1, 20])
second = ([0.2, 1.2], [0.1, 0.1], [20.05, 20.2])
overlap = grid_overlap(first, second, cell_m=1, order="Special")
assert overlap.cells == 2 and isclose(overlap.max_difference_m, 0.2)
assert isclose(overlap.worst_limit_m, hypot(0.25, 0.0075 * 20.1))
assert overlap.within_limit
```

Hand checks. Roll and yaw lines are noise-free, so each inverse returns the
injected 0.5° and 1.5°. The slope profiles are the fast line shifted by
0.32 m (slow) and 0.7 m (reciprocal), so every fast depth from 20 m to 22 m,
both ends included, gives one row: latency `0.32/(6 - 2) = 0.08 s`. Before the
pitch inverse, `calibrate` removes the timing displacement from the 0.7 m
reciprocal shift, as in the coupled example. The overlap
cells are 1 m wide from x = 0 m, y = 0 m. Cell 0 holds mean depths 20.05 m on
both lines. Cell 1 holds 20.0 m and 20.2 m: the difference is 0.2 m at mean
depth 20.1 m. The Special Order reference there is `hypot(0.25, 0.0075*20.1)
≈ 0.2919 m`, so the cell is within it by about 0.092 m. As in the worked
example, this is a repeatability diagnostic, not survey compliance.
