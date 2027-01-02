# Jack-up rig move sheet

Use the fixed-hull windows to identify when the requested preload clearance holds.
The sheet provides planning arithmetic only. It cannot establish site suitability,
brace capacity or permission to jack. It is neither a site-specific assessment nor a move procedure.

## Open check and gaps

| Case | This tool | Reference | Difference |
|---|---:|---:|---:|
| Culzean minimum hull underside above LAT | 30 m | 30 m | 0 m |
| Unit ramp, window end (hand) | 0.5 h | 0.5 h | 0 h |
| Unit triangle, rack spread (hand) | 1 mm | 1 mm | 0 mm |

[Hunt et al., PDF p. 4](https://jack-up.citystgeorges.ac.uk/wp-content/uploads/2025/09/Jackup-2017-16.pdf#page=4) give the weather deck
elevation of the Culzean wellhead platform (40 m above lowest astronomical
tide), which the jack-up cantilever has to clear, and an assumed "typical" hull
depth (10 m). Subtract depth from deck elevation. This checks the vertical datum conversion
exactly. The paper's LAT clearance differs in definition from a gap above moving water.

The hand checks are mathematical identities. On a unit ramp the gap is
1 − t, reaching half its starting value at t = 0.5. On the unit triangle,
readings of −1, 0 and 0 mm span 1 mm. These checks supply no operating limits.

A complete public comparison is **not established**. The reviewed sources do not
give coincident leg marks, chord readings, rig manual limits, ballast centres,
local soil profiles and a tide record for the same move. No manual threshold,
site tide or project load is supplied here.

## Run

From the repository root with digitalmodel on the Python path, run
`python scripts/reusable/jackup_move_sheet.py < move.json` for a Markdown sheet.
Run with `--method` to reproduce this page. The JSON object follows the keyword
arguments of `digitalmodel.marine_ops.jackup_rig_move.jackup_rig_move`.

- Supply `legs` in support order. Each of the three objects contains `name`, `xy_m`, `depth_cd_m`, `contact_tide_cd_m`, `current_mark_m`, `mark_at_bearing_flush_m`, `tip_to_bearing_m`, `draft_tip_m`, `zero_gap_tip_m`, `final_tip_m`, `diameter_m`, `profile`, `rack`, `lowering_history`.
  Plan positions are horizontal pairs in metres. Use a single chart datum (CD)
  and a level hull. Depth is positive below CD, elevations positive up.
  The optional `lowering_history` takes [hour, tide in m CD, mark in m] rows
  with `contact_tide_cd_m` set to null. Otherwise supply the contact tide.
  The current mark is the starting reference for the lowering distance.
- Each `profile` uses the existing [layered curve](../geotechnical/jackup-layered-penetration.md).
  Give `layers` from mudline down and the method inputs for the soil model.
  Each layer uses `kind`, `top_m`, `bottom_m`, `submerged_weight_kn_m3`, `su_kpa`, `friction_deg` with the strength appropriate to the soil.
- Each `rack` contains `chords`, `guide_height_m`, `manual_limit_mm`. Use three noncollinear chord triples
  (plan x and y in m, corresponding tooth elevation in mm on a common datum).
  Enter the applicable manual spread limit or null to leave the comparison open.
- Supply `operating` and a `ballast` array of added weights. Each has `force_kn`, `x_m`, `y_m`.
  The `ballast` value must be a JSON array. Write `[]` for no added ballast.
  Use effective elevated weights and a common plan origin with the supports.
- Supply `draft_m`, `draft_tide_cd_m`, `zero_gap_tide_cd_m`, `preload_hull_cd_m`,
  `min_gap_m`, `max_gap_m`, `final_tide_cd_m` and `final_gap_m`.
  For `tide` supply increasing [hour, elevation in m CD] pairs in one time
  frame or a harmonic object with `mean_cd_m`, `amplitude_m`, `period_h`, `high_water_h`, `start_h`, `end_h`.

## Reading the sheet

[Jack, Hoyle and Hunt, PDF p. 7](https://jack-up.citystgeorges.ac.uk/wp-content/uploads/2025/09/Jackup-2021-18.pdf#page=7) identify the move
measurements and the link between load and penetration. The calculations below
use level-hull geometry and vertical equilibrium.

- Contact has zero tip penetration at the contact tide less draft. The draft
  stage uses its own tide less draft. At zero gap the hull underside is at the tide.
  Preload uses the specified fixed elevation at the start of the record.
  Final elevation equals final tide plus final gap. Each gap equals hull minus tide.
- Add chart depth, hull elevation and tip penetration for vertical hull-to-tip
  length. Subtract the tip-to-bearing distance and add the flush calibration
  to read the mark. Positive deployment increases marks. Contact mark minus
  current mark gives remaining lowering at the stated contact tide. Clock time
  requires a lowering history. Linearly interpolate the first zero of contact
  mark minus recorded mark, including tide change over the same interval.
  The record must bracket contact; a recorded mark equal to the contact mark
  to rounding (1e-9 relative) is contact at that row. Supply draft and zero-gap tip depths individually.
  Give final tip depth or explicitly select `"retain_preload"`.
- For each elevated weight state solve ΣR = ΣW, ΣxR = ΣxW and ΣyR = ΣyW.
  Margin is ballasted minus operating reaction on the same leg. This compares
  the two loads discussed on [conference slide 14](https://jack-up.citystgeorges.ac.uk/wp-content/uploads/2025/09/Jackup-2023-20Rev.pdf#page=14)
  without applying a design factor. A negative margin means preload falls short
  of that operating reaction. A difference within rounding of the reactions
  (1e-9 relative to the largest) reads as zero. Neither weight state includes hull buoyancy.
- Read the first static support from full bearing engagement through the
  investigated tip limit, retaining the capacity-drop flag. The tip offset
  is already included. For the uniform-clay hand check the existing model uses
  pressure 6.34 times undrained strength plus effective overburden
  ([Hu et al., PDF p. 4, equation 5](https://jack-up.citystgeorges.ac.uk/wp-content/uploads/2025/09/Jackup-2015-11.pdf#page=4), uniform reference
  factor). A missing crossing leaves penetration unresolved. Partial engagement,
  dynamic arrest and settlement after preload are outside this model.
  Where the initial resistance already exceeds demand, the reported depth
  is the full-engagement boundary. Shallower support is unresolved.
  If the first crossing is shallower than an earlier supplied penetration,
  the sheet leaves the preload depth open because load history is missing.
  It then re-reads the capacity-drop flag on the curve below that earlier
  penetration. At or below the profile base the flag is not established.
- The largest rack phase difference is the reading range. Subtract it from the
  manual limit; a range equal to the limit to rounding (1e-9 relative) has zero
  margin. Fit a plane through the readings using the two independent chord
  differences. With elevations converted to metres, gradient magnitude is the
  tangent of apparent inclination. Multiply by vertical hull-to-guide separation
  for relative lateral offset. Distortion can mimic tilt. Absolute guide contact
  and brace stress are not established.
- Intersect tide with the closed band from hull minus maximum gap to hull minus
  minimum gap. A tide level whose gap equals a limit to rounding (1e-9 relative
  to the largest hull, gap or tide magnitude) lies on that limit. Interpolate linearly between table entries. For the harmonic,
  split the cosine at each extremum and invert by arccosine. A point window has
  no duration. The separate tracking calculation holds position until a limit
  binds, then follows that boundary. A starting correction is due before the
  record. Add cumulative travel to preload lengths and marks at unchanged tip
  depths. Rate, waves, surge, trim and equipment restrictions remain unresolved.

## Continual improvement

Validate the combined sheet against an openly released, time-aligned move record
with surveyed tip offsets and an applicable manual limit.
