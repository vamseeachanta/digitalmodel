# Jumper Installation

Runs the headless deepwater rigid-jumper installation screening workflow through
the durable workflow contract. The workflow loads the bundled GTM vessel and
rigid-jumper catalogs, evaluates the five installation phases, and writes a
small Hs sweep for downstream reporting.

Run:

```bash
uv run python -m digitalmodel examples/workflows/jumper-installation/input.yml
```

Expected outputs are written to `examples/workflows/jumper-installation/results/`:

- `input.yml`
- `input_jumper_installation_summary.json`
- `input_jumper_installation_cases.csv`

## Lift dynamic factor

State `lift_location` (`onshore`, `inshore` or `offshore`) under `constants`, and
the factor comes from DNVGL-ST-N001 (2016) Table 16-1 at the static hook load of
each jumper. To use a project value, give `daf_liftoff` instead. The run refuses
neither or both. Each case in the summary names the basis of its factor.

## Survey and fabrication fit-up

Add this optional block under `jumper_installation` in the workflow input.
It describes one physical jumper and runs once for the whole load sweep.
The example below is independent of the 15 m M-shaped jumper in `input.yml`;
its result is not a fit check of that jumper.
The following synthetic example has a 6 m horizontal span and unequal end elevations.
Its dimensions, survey errors and connector limits are demonstration inputs,
with no qualified connector basis. Confirm them against the pipe envelope,
survey specification and connector acceptance criteria before engineering use.

```yaml
metrology:
  shape: inverted-U
  crown_z_m: 5
  pipe_od_m: 0.3
  clearance_margin_m: 0.1
  samples: 30000
  seed: 41
  hubs:  # Connector order A, B. Position order east, north, up.
    - position_m: [0, 0, 0]
      heading_deg: 0
      inclination_deg: 0
      sigma_position_m: [0, 0.05, 0]
      sigma_heading_deg: 0
      sigma_inclination_deg: 0
      angular_tolerance_deg: 2
      position_tolerance_mm: 50
      position_tolerance_basis: "Synthetic demonstration limit; input to confirm"
    - position_m: [6, 0, 1]
      heading_deg: 270
      inclination_deg: 36.86989765
      sigma_position_m: [0, 0, 0]
      sigma_heading_deg: 0
      sigma_inclination_deg: 2
      angular_tolerance_deg: 2
      position_tolerance_mm: 50
      position_tolerance_basis: "Synthetic demonstration limit; input to confirm"
```

Heading is clockwise from north. Inclination is measured from upward vertical.
Both axes point from the mating face into the jumper. Reverse shop face normals
if they point toward the hub. All positions, orientations and the crown elevation
use one installed datum. Each end leg follows its axis to the crown plane. In
this example B rises 4 m and runs 3 m west, giving a 5 m leg. The crown is
3 m long, and the deflections along A to B are 90 and 53.13 degrees.
For `shape: M`, supply a positive `trough_drop_m`. The trough sits halfway
between the shoulders in plan, this distance below the crown.

By default the survey means define the fabrication target, so nominal errors
are zero by construction. To check a fabricated jumper, add `shop_ends` with
two independent end poses in A, B order. Each has `position_m`, `heading_deg`
and `inclination_deg`. Register those poses to the planned installation frame
before use. Geometry uses these fixed end poses and the specified crown and
trough dimensions. Vertices are theoretical centreline intersections. Leg and
segment lengths exclude bend takeout and weld allowances. Nonadjacent straight
segments require centreline separation greater than `pipe_od_m` plus
`clearance_margin_m`; both inputs are required, and the margin may be zero.
The diameter shall cover the installed outside envelope, including coatings.
Equality or separation unresolved at the input coordinate precision is rejected.
The finite-segment check covers crossing, parallel and skew segments, including
endpoint approaches. The geometry output records the required clearance,
minimum nonadjacent distance and numerical roundoff bound in metres. This check
uses the fixed nominal shape; it does not sample geometric clearance.
Bend radii, adjacent bend envelopes, roll
about the connector axis, seabed clearance, elastic pull-in and installation
repositioning require separate checks.

The workflow returns and saves this check in `summary.metrology`.
`connectors` lists the 3D face-centre distance in mm and axis separation in
degrees for A and B. Each hub requires its connector's `angular_tolerance_deg`,
`position_tolerance_mm` and a nonempty `position_tolerance_basis` identifying
the applicable connector acceptance criterion. The basis is returned with the
limit for traceability; its technical qualification requires separate review.
The load-screen `constants.tie_in_tolerance_mm` setting is independent and
cannot supply a missing connector limit. An error exceeding either limit fails
that connector. Floating-point ties within the coordinate or angle precision
count as equality. `nominal_fit_status` covers both connectors at the survey means.
The existing installation `screening_status` and `overall_status` cover only
the five load phases; a nominal metrology failure does not change either one.
Consumers shall inspect both the load status and `metrology.nominal_fit_status`.
Boolean values, including NumPy Boolean scalars, are rejected as measurements;
numeric zero remains valid for coordinates, angles, uncertainties and the margin.

The simulation holds both jumper ends fixed and samples independent, unbiased
Gaussian errors in all five survey coordinates at both hubs. Angular errors
are added in degrees before conversion to 3D axes. This approximation assumes
small angular uncertainties and excludes common survey datum errors and shop
measurement uncertainty. The `monte_carlo` result gives counts and estimated
probabilities for A, B and either connector, plus the sample count and seed.
A zero count means no exceedance was observed in that sample.
