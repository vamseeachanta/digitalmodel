# Signed environmental coefficient loads

The existing `OCIMFDatabase` and `EnvironmentalForces` in `ocimf.py` compute signed wind and current forces and yaw moments from tabulated coefficients.

Supply speed in m/s, density in kg/m³, area in m² and length in m. The database
uses heading in degrees and displacement in tonnes. Coefficients are signed
and dimensionless. Match each reference area to its coefficient.

- Wind uses the projected frontal and lateral areas above water. Supply measured
  areas for design use. The defaults assume a 10 m freeboard.
- For surge current, `frontal_area_current` is the reference area for `CXc`.
  The convention in Oh, Ham & Ku (2020), Eq. 7 uses length between
  perpendiculars (LBP) times draft. The default approximates LBP with length
  overall (LOA). The projected underwater frontal area (beam × draft) would
  apply a different normalization.
- Sway current and current yaw use `lateral_area_current`, also estimated as
  LOA × draft. Explicit current areas override the defaults independently.

For example, a synthetic vessel with LOA 330 m, beam 60 m and draft 22 m has
a default surge reference area of 7,260 m². If the coefficient uses a known
LBP of 320 m, supply 7,040 m² for surge.

```pycon
>>> from digitalmodel.marine_ops.marine_engineering.environmental_loading import VesselGeometry
>>> vessel = VesselGeometry(loa=330, beam=60, draft=22)
>>> vessel.frontal_area_wind, vessel.frontal_area_current
(600.0, 7260.0)
>>> vessel = VesselGeometry(loa=330, beam=60, draft=22, frontal_area_current=320 * 22)
>>> vessel.frontal_area_current, vessel.lateral_area_current
(7040.0, 7260.0)

```

For each wind or current component, dynamic pressure is `q = rho * speed² / 2`.
With the corresponding surge and lateral areas, the method returns
`Fx = q * surge_area * Cx` and `Fy = q * lateral_area * Cy` in N and
`Mz = q * lateral_area * LOA * Cm` in N·m. Wind and current use their own
headings and speeds. Their three signed components are summed independently.
`calculate_total_forces` reports the wind-direction lookup in `coefficients`
and the current-direction lookup, the one its current loads use, in
`current_coefficients`.
Regular coefficient surfaces use bilinear interpolation; a single populated
axis uses piecewise linear interpolation. Unit conversion at the boundary can
use the existing `digitalmodel.units.Q_` registry; calculations remain in SI.

Coefficient tables are commonly taken from OCIMF publications (MEG 3, MEG 4).
Verification against the original publications and coefficient tables is not established.
Callers supply qualified coefficients.

Input gaps and limits:

- Coefficient provenance, edition, validity ranges, heading/force sign convention
  and choice of reference areas and length require caller evidence.
- Port headings use a relative mirror rule; see "Port headings and signs" below.
- A heading that is not a finite number, or a displacement that is not a
  positive finite number, raises `ValueError` naming the input; booleans and
  text are refused.
- Out-of-range queries warn and clamp (no extrapolation).
- The database checks required columns but does not comprehensively reject
  nonfinite coefficient data or conflicting rows. Geometry and environmental
  inputs are checked separately for finite values and valid ranges.
- The database is indexed by displacement in tonnes; tables indexed by another
  parameter (for example water-depth/draft ratio) must be selected or
  interpolated by the caller before use.
- Supply project densities explicitly. Defaults are 1.225 kg/m³ for air and
  1,025 kg/m³ for water.

## Port headings and signs

`get_coefficients` wraps any heading to [0, 360). The result's `heading` is
that wrapped request; `table_heading` is the angle the table was interpolated at.
Accepted input: a finite real heading (Python or NumPy integer or float
scalar) and a positive finite displacement. NaN, infinite, boolean (Python or
NumPy), `None`, text, complex, date, time and timedelta values, and arrays of one or more
dimensions,
raise `ValueError` naming the input (#7849).

Sign rule. For a hull and superstructure symmetric about the centreline,
reflection in the centreline plane maps heading `h` to `360 - h`, keeps `Fx`,
and reverses `Fy` and `Mz` (`Mz = x Fy - y Fx` about a centreline origin). So
`CX(360 - h) = CX(h)`, `CY(360 - h) = -CY(h)` and `CM(360 - h) = -CM(h)`.
The rule is relative: it holds whichever side `+y` points to and whether the
table's headings give the direction the flow comes from or goes toward, as long
as headings are measured from the vessel's longitudinal axis and the caller
uses the table's own convention for both angle and sign. The database does not
fix an absolute convention; the table's source defines it.

When it applies:

- A table with no sample between 180 and 360 degrees (0–180, optionally with a
  360 row identical to the 0 row as a closure) is mirrored: a heading `h` above
  180 is read at `360 - h` with `CYw`, `CMw`, `CYc` and `CMc` negated.
- A table with any sample strictly between 180 and 360 degrees holds its own
  port data and is read directly, without mirroring. Its port samples must
  span the port arc at every displacement: the largest gap among 180, the
  port headings and 360 may not exceed the largest step among the 0–180
  headings, or the table is rejected with `ValueError` ("partial port
  coverage"). Example, using the linear synthetic table of
  `tests/.../test_ocimf_port_heading_sign.py` (`CYw = 0.5 × (180 - h)/90`
  above 90 degrees, so `CYw(195) = -0.083333` and the true `CYw(270)` is
  `-0.5`): a 0–195 table in 15-degree steps would read 270 degrees between
  195 and the 360 closure: `CYw = -0.083333 × 90/165 = -0.045455` instead of
  `-0.5`, about 9 % of the right size, with no warning.
  The heading and displacement columns must be finite numbers.
- Such a table needs no 360 row: at each displacement that has 0-degree rows and no
  360-degree row, its 0-degree rows are also used as 360-degree rows, so a heading between its last port heading and
  360 interpolates toward the 0 row. Example: a mirror table tabulated 0–345
  in 15-degree steps, wind 30 m/s, 5,000 m²: at 352.5 degrees
  `CXw = (0.833333 + 1) / 2 = 0.916667` and
  `CYw = (-0.083333 + 0) / 2 = -0.041667`, so
  `Fy = 551.25 × 5,000 × -0.041667 = -114,843.75 N`. Before the #5974 fix the
  heading was folded to 7.5 degrees with the starboard sign
  (`CYw = +0.041667`, `Fy = +114,843.75 N`). A table with no
  0 row is not closed, and headings outside its range are clamped.
- A 360 row that differs from the 0 row, with no other port sample, is
  ambiguous and is rejected with `ValueError`.
- Port samples must cover every displacement or none. A table with port
  samples at some displacements only is rejected with `ValueError`, because
  interpolation across displacements cannot mix mirrored and directly read
  samples. Coverage is checked per displacement; `vessel_type` is not used,
  so blank `vessel_type` fields do not change the check.
- `table_heading` is the angle actually used: a heading outside the table's
  range is clamped to it (with a warning), and `table_heading` records the
  clamped angle while `heading` keeps the request.
- An asymmetric hull or load (for example an offset superstructure) does not
  satisfy the symmetry assumption; supply a full 0–360 table for it.

Caller corrections. Before #5974 the database returned the starboard sign
for port headings. A caller that negated `CY`/`CM` itself for headings above
180 on a 0–180 table must remove that correction; otherwise the sign is
reversed twice. Example: wind 30 m/s at 315 degrees, `rho = 1.225`,
lateral area 5,000 m², `CY(45) = 0.25`: the database now gives
`Fy = -551.25 × 5,000 × 0.25 = -689,062.5 N`; applying the old correction
again gives `+689,062.5 N`.

Full 0–360 tables are also affected. Before #5974 the database folded every
heading above 180 to `360 - h` even when the table held port rows, so those
rows were never used. Port rows now take effect. Example: a table whose
315-degree row has `CYw = -0.50` and whose 45-degree row has `CYw = 0.25` gave
`+0.25` at 315 degrees, `Fy = 551.25 × 5,000 × 0.25 = +689,062.5 N`; it now
gives `-0.50`, `Fy = 551.25 × 5,000 × -0.50 = -1,378,125 N`. A caller that
kept a manual negation for the old fold gets `+1,378,125 N`. Users of full
tables should remove any workaround for the old fold.

`calculate_total_forces` reports the lookup at the wind heading in
`coefficients` (the wind loads use its `CXw`, `CYw`, `CMw`) and the lookup at
the current heading in `current_coefficients` (the current loads use its
`CXc`, `CYc`, `CMc`). Read current coefficients from `current_coefficients`;
the current fields of `coefficients` are at the wind heading.
