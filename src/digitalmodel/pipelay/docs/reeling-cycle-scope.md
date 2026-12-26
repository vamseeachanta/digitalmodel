# Reeling cycle: section moment-curvature (scope, issue #5870)

**Status.** First and second slices delivered: `digitalmodel.pipelay.moment_curvature` gives
the bending moment of a circular tube at a given curvature for an
elastic-perfectly-plastic (EPP) material, and the residual curvature after
elastic unloading; `digitalmodel.pipelay.reeling_cycle` carries the section
through a reverse bend and gives the straightener setting for zero residual.
The fourth slice, `digitalmodel.pipelay.reeling_stages`, adds bilinear
kinematic hardening and the aligner stage; see [reeling-stages.md](reeling-stages.md).
The fifth slice, `digitalmodel.pipelay.ramberg_osgood`, gives the monotonic
Ramberg-Osgood tube moment. Reverse bending with Ramberg-Osgood and the liner
screen are not established yet; they are among the later slices listed below.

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

## Second slice: EPP curvature history and straightener setting

`digitalmodel.pipelay.reeling_cycle` carries the EPP section through a
curvature history. `FibreSection` keeps the plastic strain of each fibre, so
reverse bending, release and re-bending follow from the stored state.
`masing_reverse_moment` gives the reverse curve in closed form, and
`straightener_curvature_for_zero_residual` uses it to find the reverse bend
that leaves the pipe straight. The doubled (Masing) branch holds between the
peak and the opposite peak (`|kappa| <= |kappa_p|`); beyond either end the
section is back on the monotonic curve, so the moment never exceeds `M_p`.
At section level the reverse curve re-yields after a curvature change of
2 kappa_y. Each fibre keeps fixed yield limits, so no material Bauschinger
effect is modelled.

Same illustrative tube, reel curvature 0.125 1/m:

| Quantity | Value |
|---|---|
| Residual curvature after release from the reel | 0.1038 1/m |
| Residual after straightening to zero curvature | 0.0208 1/m |
| Reverse curvature for zero residual | -0.0210 1/m (radius 47.7 m) |
| Outer-fibre accumulated plastic strain: reel on / after straightener | 0.0149 / 0.0305 |

Table 2. EPP reeling cycle for the illustrative tube; values from
`reeling_cycle`, checked in `tests/pipelay/test_reeling_cycle.py` (fibre
model against Masing's rule, outer-fibre strains by hand).

## Third slice: residual curvature against the straightener setting

`residual_curvature_after_straightener` gives the residual curvature after the
reel bend, a straightener bend to a stated curvature and elastic release
(Masing reverse curve). `straightener_sensitivity` tabulates it for a list of
settings with the equivalent efficiency `1 - residual / kappa_reel`, the
quantity `run_reel_lay` takes as the fixed input `straightener_efficiency`.

| Straightener curvature (1/m) | Residual curvature (1/m) | Equivalent efficiency |
|---|---|---|
| 0 (straightened to zero curvature) | 0.02085 | 0.833 |
| -0.0100 | 0.01092 | 0.913 |
| -0.01994 (zero-residual setting -5 %) | 0.00104 | 0.992 |
| -0.02098 (zero-residual setting) | 0 | 1.000 |
| -0.02203 (zero-residual setting +5 %) | -0.00104 | 1.008 |

Table 3. EPP straightener sensitivity for the illustrative tube, reel curvature
0.125 1/m; values from `straightener_sensitivity`, checked against the fibre
model in `tests/pipelay/test_reeling_cycle.py`.

Near the zero-residual setting the residual changes by about 0.995 1/m per
1/m of straightener curvature (slope `1 - M'/EI`; only the elastic core
stiffens the reverse-plastic section). A 5 % error in the setting gives a
residual of about 1 % of the reel curvature (efficiency 0.992 or 1.008). The
fixed 0.95 of the template corresponds to a straightener curvature between
-0.010 and -0.020 1/m for this tube; it is not established as a design value,
because the EPP model omits hardening.

## Next slices (not established)

1. Bilinear kinematic hardening and the aligner bend are delivered in the
   fourth slice ([reeling-stages.md](reeling-stages.md)). Linear kinematic
   hardening leaves the zero-residual straightener setting unchanged;
   The monotonic Ramberg-Osgood moment is delivered in the fifth slice
   (`ramberg_osgood`); its effect on the straightener setting (Masing reverse
   bending) is not established.
2. Accumulated plastic strain per step as the ECA input; out-of-straightness
   from the residual curvature; use of `straightener_sensitivity` in
   `run_reel_lay` in place of the fixed efficiency (residual curvature against
   the setting is delivered in the third slice).
3. Liner screen for mechanically lined pipe (second cue on #5870), once the
   section history exists. The wrinkle-onset criterion needs a public source
   before use.
4. One published full reeling case as the known answer for the cycle; not yet
   chosen.
