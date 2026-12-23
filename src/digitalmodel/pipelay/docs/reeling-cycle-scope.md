# Reeling cycle: section moment-curvature (scope, issue #5870)

**Status.** First slice delivered: `digitalmodel.pipelay.moment_curvature` gives
the bending moment of a circular tube at a given curvature for an
elastic-perfectly-plastic (EPP) material, and the residual curvature after
elastic unloading. The reeling cycle, hardening and the liner screen are not
established yet; they are the later slices listed below.

## Why

`workflow.run_reel_lay` takes the residual curvature after straightening as
`(1 - straightener_efficiency) * kappa_reel`, with `straightener_efficiency`
0.95 in the template (`screening-basis.md`, E6). That fraction is an input, not
a calculated result. A section model shows why it cannot stand for the
straightener: elastic springback from the reel removes only a small part of the
reel curvature, and the rest has to be removed by reverse bending.

Illustration (inputs chosen for the test, no grade or project asserted):
D 0.2731 m, t 0.013655 m (D/t 20), E 207 GPa, sigma_y 450 MPa, reel radius 8 m.

| Quantity | Value |
|---|---|
| Yield curvature kappa_y = 2 sigma_y / (E D) | 0.01592 1/m |
| Reel curvature 1/R and ratio kappa / kappa_y | 0.125 1/m, 7.85 |
| Outer-fibre strain D / (2R) | 0.01707 |
| M / M_y at the reel (M_p / M_y = 1.338) | 1.334 |
| Residual curvature after springback only | 0.1038 1/m (83 % of reel curvature) |

Table 1. EPP section at the reel for the illustrative tube; values from
`moment_curvature_table`, checked in `tests/pipelay/test_moment_curvature.py`.

## Method of the first slice

Plane sections, EPP stress, no ovalisation, axial force, pressure or hardening.
A thin ring has the closed form `M/M_y = (2/pi)(phi asin(1/phi) + cos(asin(1/phi)))`
for `phi > 1`; the thick tube is the radial integral of the rings. Derivation in
the module docstring.

Comparators (class `closed-form`, with one numerical cross-check):

- thin-ring limits 1 at first yield and 4/pi fully plastic;
- `M = E I kappa` in the elastic range;
- `M_p = sigma_y (D^3 - D_i^3) / 6` in the plastic limit, and `16 / (3 pi)` for a solid bar;
- an independent fibre-grid integration of the annulus, agreement within 1e-4.

## Next slices (not established)

1. Curvature history of the cycle: reel on, reel off, aligner, straightener,
   with reverse bending. Requires a material model that unloads and reloads
   (kinematic hardening, Ramberg-Osgood), so the Bauschinger effect appears.
2. Accumulated plastic strain per step as the ECA input; residual curvature and
   out-of-straightness against the straightener setting, replacing the fixed
   efficiency in `run_reel_lay`.
3. Liner screen for mechanically lined pipe (second cue on #5870), once the
   section history exists. The wrinkle-onset criterion needs a public source
   before use.
4. One published full reeling case as the known answer for the cycle; not yet
   chosen.
