# Signed environmental coefficient loads

A legacy engineering workbook uses coefficient lookup and dynamic pressure to
prepare wind and current forces and yaw moments. The existing `OCIMFDatabase`
and `EnvironmentalForces` in the adjacent `ocimf.py` compute this method; no
parallel calculation is added. The tests use illustrative examples chosen
independently of the source.

Supply speed in m/s, density in kg/m³, projected frontal and lateral areas in m²,
and reference length in m. The coefficient database uses heading in degrees and
displacement in tonnes. Coefficients are dimensionless signed values. Supply
all projected areas and both densities explicitly; the class defaults and
estimated areas are outside the verified source method.

For each wind or current component, dynamic pressure is `q = rho * speed² / 2`.
The method returns `Fx = q * frontal_area * Cx`,
`Fy = q * lateral_area * Cy` in N and
`Mz = q * lateral_area * length * Cm` in N·m. Wind and current use their own
headings and speeds. Their three signed components are summed independently.
Regular coefficient surfaces use bilinear interpolation; a single populated
axis uses piecewise linear interpolation. Unit conversion at the boundary can
use the existing `digitalmodel.units.Q_` registry; calculations remain in SI.

The source names **OCIMF**, **MEG 3** and **MEG 4**; **clause not stated in source**.
These references identify the source's stated basis, without establishing a
particular edition, clause, coefficient table, or certification of this method.
No coefficient tables or acceptance criteria are supplied by these additions.

Input gaps and limits:

- Coefficient provenance, edition, validity ranges, heading/force sign convention
  and choice of reference areas and length require caller evidence.
- The existing database folds headings to 0–180 degrees without reversing
  lateral force or yaw sign. Resolve the physical quadrant convention upstream.
- Out-of-range queries warn and clamp. The source's VBA interpolation may
  extrapolate; these behaviors are not interchangeable.
- The database checks required columns but does not comprehensively reject
  nonfinite data, conflicting rows, or physically invalid geometry and speeds.
  The new tests establish only the existing missing-column rejection behavior;
  they do not establish full physical input validation.
- A source depth/draft axis is dimensionless. It is not a displacement axis;
  callers must select or interpolate the correct source table before invoking
  this displacement-indexed database for physical calculations.
- Source errors, missing inputs and external links cannot be qualified by cached
  values alone. No missing density, load coefficient, gravity, material modulus,
  empirical constant or acceptance threshold is inferred.

Mooring component catalogues, line geometry, nonlinear rope/fender polynomial
fits, damping adjustments, hydrostatics and solver-input formatting remain
outside this regression addition. Generic chain-property estimates elsewhere
in the repository use a different method and are not equivalent to the source
component formula block. No existing implementation is changed to fit caches.
