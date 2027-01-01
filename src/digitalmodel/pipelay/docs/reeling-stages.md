# Reeling cycle by stage: moment-curvature with kinematic hardening (#5870)

**Answer.** `digitalmodel.pipelay.reeling_stages` traces one pipe section through
reel on, reel off, aligner and straightener, and reports the moment, the
outer-fibre strain and the accumulated plastic strain at each stage. For the
illustrative tube below, the zero-residual straightener curvature is
-0.02098 1/m (radius 47.7 m). The outer fibre accumulates 0.0491 plastic strain
over the cycle (elastic-perfectly-plastic, EPP). With linear kinematic
hardening (tangent modulus 2 % of E) it accumulates 0.0481. Code strain
thresholds are caller inputs; the DNV-ST-F101 values are not established in
this repository (see "Code thresholds").

## Material and parameters

Bilinear stress-strain curve with kinematic hardening (Prager's rule):

| Parameter | Symbol | Illustrative value | Basis |
|---|---|---|---|
| Young's modulus | E | 207 GPa | illustrative input, as in slices 1-3 |
| Yield stress | sigma_y | 450 MPa | illustrative input; caller chooses SMYS or measured yield |
| Tangent modulus ratio | h = E_t / E | 0, 0.01, 0.02 | sensitivity values; no grade data asserted |
| Outer diameter, wall | D, t | 0.2731 m, 0.013655 m | illustrative input, D/t 20 |
| Reel and aligner bend radius (to pipe centreline) | R_reel, R_al | 8 m, 10 m | illustrative input |

Table 1. Inputs of the worked example; no project, grade or vessel is asserted.

The reverse bend yields after a stress change of 2 sigma_y (kinematic hardening),
so a Bauschinger effect appears at fibre level only through the moving elastic
range. Non-linear (Ramberg-Osgood) hardening, ovalisation, back tension,
internal pressure and the liner are not represented.

## Method

Two independent routes, compared in `tests/pipelay/test_reeling_stages.py`:

1. **Closed form.** The bilinear kinematic fibre equals a linear spring of
   modulus h E in parallel with an EPP element of modulus (1 - h) E and yield
   stress (1 - h) sigma_y. The section moment is therefore
   `M = h E I kappa + (1 - h) M_epp(kappa)`. The section is a parallel set of EPP
   fibres, so Masing's rule with its memory rules is exact. These are the
   extended Masing rules 2-4 of MCEER-15-0002 (Bolisetti and Whittaker, 2015,
   sec. 2.1.2.2, p. 10, after Kramer 1996): each reversal starts the doubled
   branch `M_p + 2 M_mono((kappa - kappa_p)/2)` (rule 2); a branch past the
   earlier maximum returns to the monotonic curve (rule 3); a branch that
   crosses the curve of an earlier cycle closes that inner loop and follows
   the earlier branch (rule 4). The report states the rules for soil; the
   parallel-fibre form is what makes them exact for the tube.
2. **Fibre model.** `KinematicFibreSection` keeps plastic strain and back stress
   in 11 520 fibres of the annulus and one zero-area fibre at the outer radius.
   One return-mapping step is exact for a monotone increment.

The stage curvatures are: reel on `+1/R_reel`; reel off, the span to the
aligner (straight by default); aligner `+1/R_al` (same sense by default; the
sense depends on the vessel layout and is an input); straightener, a reverse
bend; release, elastic. The release is checked on the same Masing path:
moving on to the elastic residual curvature must bring the moment back to
zero (within 1e-9 M_y), and the outer-fibre accumulated plastic strain must
not grow (within 1e-9 of the yield strain), otherwise the report refuses the
setting. The second check catches a release just past `2 kappa_y`, where only
a thin outer layer yields and the moment left is tiny. The zero-residual solver does
not apply this check to its trial points, only to the solution.

## Hand checks

| Check | Hand value | Code value |
|---|---|---|
| Yield curvature 2 sigma_y / (E D) | 0.015920 1/m | 0.015920 1/m |
| Reel strain D / (2 R_reel) | 0.017069 | 0.017069 |
| Aligner strain D / (2 R_al) | 0.013655 | 0.013655 |
| Thin-wall plastic moment 4 R_m^2 t sigma_y | 413.61 kN m | 413.61 kN m |
| Exact EPP tube M_p = sigma_y (D^3 - D_i^3) / 6 | 4 R_m^2 t sigma_y + sigma_y t^3/3 = 414.00 kN m | 414.00 kN m |

Table 2. Hand checks; the thin-wall formula is 0.09 % below the exact tube value
at D/t 20 (ratio t^2 / (12 R_m^2)).

## Stage results

| Stage | Curvature (1/m) | M/M_y, h = 0 | M/M_y, h = 0.02 | Nominal strain | Accumulated plastic strain, h = 0 | Accumulated plastic strain, h = 0.02 |
|---|---|---|---|---|---|---|
| Reel on | 0.125 | 1.334 | 1.464 | 0.017069 | 0.014895 | 0.014597 |
| Reel off | 0 | -1.309 | -1.283 | 0 | 0.027616 | 0.027063 |
| Aligner | 0.100 | 1.315 | 1.415 | 0.013655 | 0.036923 | 0.036184 |
| Straightener | -0.02098 | -1.318 | -1.318 | 0.002865 | 0.049096 | 0.048114 |

Table 3. Outer fibre at each stage, zero-residual straightener setting. M_y is
309.46 kN m and M_p/M_y is 1.338. EPP accumulated strains equal the hand sum of
`|delta eps| - 2 eps_y` per reversal.

Findings bound to their comparators:

- The zero-residual straightener curvature is -0.02098 1/m for h = 0, 0.01 and
  0.05: linear kinematic hardening adds a spring term that leaves no residual,
  so the setting equals the EPP value of the third slice (agreement 1e-9). A
  non-linear hardening curve may move it; that is not established here.
- The reel-off/aligner loop closes during the straightener bend, so the setting
  equals the reel-plus-straightener setting of the second slice (1e-9).
- Straightened to zero curvature, the residual is (1 - h) times the EPP
  residual: 0.02085 1/m (EPP) and 0.02043 1/m (h = 0.02). The equivalent
  efficiencies are 0.833 and 0.837, below the template's fixed 0.95.
- The fibre model agrees with the closed form within 3e-4 of the moment at
  every stage, and its release leaves less than 1e-5 of the reel curvature.

## Code thresholds

`reeling_cycle_report` compares each stage with two caller-supplied values:
`nominal_strain_threshold` (the total nominal strain above which a code
requires an engineering critical assessment) and
`accumulated_plastic_strain_threshold` (the accumulated plastic strain above
which a code adds plastic-deformation material requirements). The DNV-ST-F101
values for both are not established in this repository: the official DNV
edition was not reachable from the worker's network, and values are taken only
from the standard itself. The second reader is asked to supply the edition,
clause and value before the comparison is used for a decision.

## ECA inputs and out-of-straightness

`reeling_cycle_eca_inputs` runs the stage report and returns the peak
outer-fibre nominal strain and its stage, the outer-fibre accumulated plastic
strain after the cycle (the plastic pre-strain an ECA takes as input), the
residual curvature and the mid-span out-of-straightness `|kappa_res| L^2 / 8`
over a caller-given span. `tests/pipelay/test_reeling_eca_inputs.py` checks
the accumulated plastic strain by hand for an EPP case (0.0475956) and the
residual curvature against the second-slice EPP route.

## Liner wrinkle screen

`liner_screen.liner_wrinkle_screen` takes the stage curvatures of the report
and gives the compressive strain of a bonded liner at its mean radius on the
reel intrados and on the reel extrados, so a reverse bend flags the opposite
side. The default onset is the classical thin-cylinder axial buckling strain
`t / (r sqrt(3 (1 - nu^2)))`, an indicative value that ignores host support,
liner plasticity and imperfections; a qualified onset can be given instead.
`tests/pipelay/test_liner_screen.py` checks 0.0149568 for a 3.000 mm liner in
the illustrative tube (unpressurised reel-on utilisation 1.0145).

With closed ends, the screen estimates the effect of `internal_pressure_pa`
on the liner at each stage. The stage curvatures stay fixed. The wrinkle
flag uses `utilisation`, which subtracts the elastic Lamé strain from the
bending compression before dividing by onset. The separate estimate
`utilisation_fully_plastic_relief` subtracts the curvature magnitude times
the fully plastic neutral-axis shift of the host. Both calculations limit
compression to a minimum of zero and omit radial support from pressure.

At 2.5 MPa and a Poisson ratio of 0.3, the elastic relief is 1.625897e-5
and the shift is 4.592372 mm. The two reliefs are equal at a curvature
magnitude of `1.625897e-5 / 0.004592372 ≈ 0.00354043` m⁻¹. At reel on
(0.125 m⁻¹), elastic utilisation is higher (1.0135 versus 0.9762) and
the screen flags a wrinkle. At a reel-off curvature of ±0.001 m⁻¹,
elastic utilisation is lower (0.00702931 versus 0.00780932) and both
estimates are below onset.

## Not established

- A published full reeling case as the known answer for the cycle (#2765).
- Ramberg-Osgood hardening in reverse bending and its effect on the
  straightener setting (the monotonic moment is in `ramberg_osgood`).
- DNV-ST-F101 threshold values (above).
- Wiring `reeling_cycle_eca_inputs` into `workflow.run_reel_lay` in place of
  `straightener_efficiency`.
