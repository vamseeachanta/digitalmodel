# Gap note: lateral buckling and pipeline walking screening

Issue: [#4662](https://github.com/vamseeachanta/digitalmodel/issues/4662)
Date: 2026-12-13

## Answer

digitalmodel can already tell whether a heated line is likely to buckle
laterally, but it cannot say how far apart the buckles will be, how much
expansion each one takes, or whether the line will walk. The smallest useful
next step is a pure-function axial force profile module that gives the
virtual anchor spacing and a short-line (walking possible) flag. Walking rate
and soil friction derivation follow as separate modules.

## What exists today

| Module | What it does | What it does not do |
| --- | --- | --- |
| `subsea/pipeline/lateral_buckling.py` | Config-driven runner. Builds the effective axial force profile along the route, finds anchor lengths from axial friction, and compares the force at the anchors with a Hobbs-type critical load and a route-curve load (Pass/Fail). | No buckle spacing, no feed-in, no walking. Works in inches internally. |
| `subsea/pipeline/global_buckling/` | Hobbs (1984) closed-form modes 1 to 4 and the periodic mode: buckle length, amplitude, moment, critical temperature. `effective_driving_force` gives the fully restrained force. | Elastic equilibrium paths only, not a DNV-RP-F110 acceptance check. |
| `subsea/pipeline/upheaval_buckling.py` | Upheaval check with uplift and burial resistance. | Vertical mode only. |
| `subsea/pipeline/thermal_expansion.py` | Free thermal growth, `L * alpha * dT`. | No restraint or friction. |
| `geotechnical/soil_profile.py` | Layered soil with type and strength. | No pipe-soil axial or lateral friction model. |
| `structural/analysis/wall_thickness_codes/dnv_st_f101.py`, `structural/stress/vm_stress.py` | DNV-ST-F101 checks and combined stress. | Not yet wired to buckle moments. |

The design-screen catalog
(`asset_integrity/data/ffs_design_screen_catalog.yml`) still lists lateral
buckling as `status: none`, "no engine with a verdict". That entry is accurate
for a DNV-RP-F110 verdict.

## What a screening module needs

Method basis: DNV-RP-F110 (global buckling of submarine pipelines) and the
SAFEBUCK JIP guideline, which treat a buckle as a controlled feature and check
the line between buckles rather than prevent buckling outright.

**Inputs**

- Pipe: OD, wall thickness, E, alpha, Poisson's ratio, submerged weight
  (empty, flooded, operating).
- Loads: design and operating pressure and temperature profile along the
  route, including the heat-up and cool-down transient; lay tension; end
  tensions (riser or spool).
- Soil: axial and lateral friction coefficients, each as breakout and
  residual values with lower, best and upper estimates. Drained versus
  undrained axial response for clay should be stated, not assumed.
- Route: length, seabed slope, as-laid curve radii, planned buckle initiators
  (sleepers, residual curvature sections, distributed buoyancy).

**Checks, in order**

1. Effective axial force profile: fully restrained force
   `S_fr = H - p_i A_i (1 - 2 nu) - E A alpha dT`, capped near each end by
   axial friction `f_a = mu_a W`.
2. Short or long line: the line is short when friction cannot build full
   restraint before mid-line, that is when `f_a L / 2 < |S_fr|` (with zero end
   tension). Short lines and lines with end tension or slope are candidates
   for walking.
3. Buckle triggering: critical force from the existing Hobbs package or a
   route-curve force `f_lateral * R`, compared with the profile.
4. Virtual anchor spacing: between two buckles of post-buckle force `P_b`,
   friction rebuilds force over a half-spacing `(|S_fr| - |P_b|) / f_a`, so
   `VAS = 2 (|S_fr| - |P_b|) / f_a`. Expansion feed-in per buckle follows from
   the strain relief over that length.
5. Buckle integrity: moment and strain from the feed-in, checked against
   DNV-ST-F101 load-controlled or displacement-controlled criteria; cyclic
   strain range for fatigue.
6. Walking: per-cycle axial displacement for the three classic drivers
   (end tension, seabed slope, thermal transient), after Carr, Sinclair and
   Bruton (OTC 17945, 2006). Cumulative walk over design life, compared with
   tie-in and spool allowable displacement.

## Reuse

- Fully restrained force and pipe section: `global_buckling.models.PipeSection`
  and `effective_driving_force`.
- Critical force: `global_buckling.critical_state` and `governing_mode`.
- Soil friction values: `global_buckling.models.SoilResistance` today; a later
  `geotechnical` pipe-soil friction function (embedment and residual friction
  from `soil_profile`) is a separate gap.
- Strain and stress acceptance: `dnv_st_f101.py`, `vm_stress.py`.
- The existing `lateral_buckling.py` runner should call the new pure
  functions rather than keep its own anchor-length logic.

## Proposed first module

`subsea/pipeline/global_buckling/axial_profile.py`, SI, pure functions, no
config files:

- `friction_force_per_length(W, mu_a)`
- `anchor_length(S_fr, f_a, end_tension=0)`
- `is_short_line(S_fr, f_a, length, end_tensions=(0, 0))`
- `virtual_anchor_spacing(S_fr, P_b, f_a)`
- `feed_in_per_buckle(S_fr, P_b, f_a, E, A)`

Tests (`tests/subsea/pipeline/test_axial_profile.py`): hand-calculated cases
for each function; symmetry of the profile; `VAS` goes to zero as `P_b`
approaches `S_fr`; the short/long boundary at exactly `f_a L / 2 = |S_fr|`;
input validation (zero or negative friction, `|P_b| > |S_fr|`); and agreement
with `effective_driving_force` for the restrained force. Walking rate is the
second module, with its own tests against published worked examples.

## Sources

- ISOPE 2015, paper 15TPC-0930, "Lay Method to Allow for Direct Tie-in of
  Pipelines". Saved to
  `digitalmodel-data/references/pipeline/ISOPE2015-15TPC-0930-Nystrom-lay-method-direct-tie-in.pdf`.
  The free file is the first page only. It describes residual curvature
  sections made by the reel-lay straightener as a buckle and expansion control
  method (25 sections of 70 m at about 0.2 % residual strain on a 26 km line).
  This is a candidate initiator type for check 3.
- OMAE2017-61282, "Advanced 3-D FEA Modelling for a Modern and
  Multidisciplinary Pipeline Design Approach". Not downloaded: the
  ResearchGate page requires a sign-in. Its 3D FEA approach is the higher-tier
  check that a screening module would hand off to.
