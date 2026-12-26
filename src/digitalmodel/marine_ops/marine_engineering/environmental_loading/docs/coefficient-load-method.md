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
- The existing database folds headings to 0–180 degrees without reversing
  lateral force or yaw sign. Resolve the physical quadrant convention upstream.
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
