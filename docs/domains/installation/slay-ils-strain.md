# In-line structure strain during S-lay

**What it answers:** does the pipe at the ends of a rigid in-line structure (ILS: tee, valve, sled) stay within the DNV-ST-F101 simplified laying criteria while the structure passes over the stinger and through the sagbend?

A rigid structure cannot follow the curve of the stinger or the sagbend. The pipe at its ends takes up the missing rotation, so the strain there is higher than in the plain pipe. The existing [pipelay screen](pipelay-screening.md) covers plain pipe only.

This is a static screen. It does not clear an installation.

## Run it

```sh
uv run python -m digitalmodel examples/workflows/slay-ils-screening/input.yml
```

The input uses `pipelay.method: S-Lay-ILS`. No licensed solver is needed.

| Block | Key | Meaning |
| --- | --- | --- |
| `pipe` | `outer_diameter_m`, `wall_thickness_m`, `grade` | Steel pipe; grade X52, X60, X65 or X70 |
| `pipe` | `submerged_weight_n_per_m` | Empty pipe in water, with coatings |
| `lay` | `water_depth_m`, `firing_line_height_m` | Height is the pipe centreline above the sea; optional, default 0 |
| `lay` | `stinger_radius_m`, `tension_kn` | Radius to the pipe centreline; tension at the start of the stinger |
| `lay` | `stinger_exit_angle_deg`, `roller_spacing_m`, `weight_in_air_n_per_m` | Optional; direct model only |
| `structure` | `length_m`, `mass_t`, `displaced_volume_m3`, `added_buoyancy_kn` | Rigid length; the submerged weight follows from the other three |
| `structure` | `end_rotational_stiffness_mnm_per_rad` | Moment per unit rotation between pipe and structure |
| `criteria` | `analysis`, `dynamic_factor` | `static`, or `dynamic` with your own factor on static strain |
| | `model` | `direct`, `surrogate` or `both`; the direct model decides when both run |

Give `stinger_exit_angle_deg` only when the stinger is shorter than the arc length the output asks for. It uses a softer contact at the stinger end, which can cost up to 10 % of strain for a very short structure.

Table 1. Main inputs. Unknown keys are rejected, and every default used is listed in the output.

The summary lists each check with its demand and limit, the structure position that governs, and the stinger arc length the pipe needs. A JSON copy of the input and a manifest with SHA-256 digests are written beside it.

### Example result

A 16 in X65 pipe with a 4 m, 6 t tee over a 230 m stinger passes at a utilisation of 0.63.

| Check (direct model) | Demand | Limit | Utilisation |
| --- | ---: | ---: | ---: |
| overbend strain, pipe alone | 0.101 % | 0.250 % | 0.41 |
| sagbend equivalent stress, pipe alone | 98 MPa | 392 MPa | 0.25 |
| overbend strain, structure ends | 0.158 % | 0.250 % | 0.63 |
| sagbend equivalent stress, structure ends | 228 MPa | 392 MPa | 0.58 |

The surrogate gives a utilisation of 0.66 with its upper estimate. The structure raises overbend bending strain from 0.089 % to 0.146 %. The pipe needs 124 m of stinger arc (31°).

![Strain at the structure ends by position](slay-ils/strain-by-position.png)

Figure 1. Example case. The overbend strain peaks just before the pipe ahead of the structure leaves the stinger.

## Limits

| Grade | SMYS (MPa) | Overbend strain, static | Overbend strain, dynamic |
| --- | ---: | ---: | ---: |
| X52 | 360 | 0.205 % | 0.260 % |
| X60 | 415 | 0.230 % | 0.290 % |
| X65 | 450 | 0.250 % | 0.305 % |
| X70 | 485 | 0.270 % | 0.325 % |

Table 2. Overbend limits. In the sagbend the equivalent stress must stay below 87 % of SMYS, for static and dynamic analysis.

Source: [Yu and others (2013)](https://doi.org/10.2478/IJNAOE-2013-0156), Table 5 and the paragraph above it, quoting DNV-OS-F101 (2012). The licensed standard was not consulted. **Confirm the limits, and that the simplified criteria apply at a stiffness change, in the edition that governs your project.**

- Overbend demand is bending strain plus tension over EA.
- Sagbend demand is the von Mises stress at the seabed, with external pressure on an empty pipe. The output also gives the bending strain at which that stress reaches the limit.

## Method

**Direct model.** Corotational beam elements run from the firing line to the seabed, with large rotations, frictionless contact and constant lay tension. The steel follows a Ramberg-Osgood curve through SMYS at 0.5 % total strain, with an assumed exponent of 25. The structure is a rigid body with a rotational spring at each end. It is moved from the stinger to the seabed, and each position is solved on its own.

**End equations.** Two beam equations give the strain at the structure ends directly:

- Sagbend, elastic: `k = (W/(2H) + λ·w/H) / (λ + c)`, with `λ = √(EI/H)` and `c = EI/k_end`.
- Overbend: a straight body on a convex arc, with the pipe leaving the arc at both ends and landing again further along.

Both are also solved with the real steel curve, because yielding concentrates strain at the ends.

**Surrogate.** The strain is the end-equation strain times `exp(polynomial)` in seven or eight dimensionless inputs. The coefficients are plain numbers in `src/digitalmodel/installation/pipelay/ils/data/surrogate.json`. Screening checks both the pipe alone and the estimated strains at the structure ends. The upper estimate multiplies the prediction by a factor that covered 99 % of cross-validated cases.

## Hand checks

| # | Check | By hand or published | Beam model |
| ---: | --- | ---: | ---: |
| 1 | Seabed tension of a natural catenary, `T - w·h` | 505.5 kN | 505.5 kN |
| 2 | Strain of pipe on the stinger, `D/(2R)` | 0.1355 % | 0.1355 % |
| 3 | Elastic strain at a structure resting on the stinger | 0.261 % | 0.260 % |
| 4 | Elastic strain at a heavy structure in the sagbend | 0.1227 % | 0.1207 % |
| 5 | Published 16 in S-lay case: largest sagbend moment | 250 kNm | 255 kNm |
| 5 | Same case: steepest slope | 35° | 35.3° |
| 5 | Same case: seabed tension | 300 kN | 300 kN |

Table 3. All five run in `tests/installation/ils/test_hand_checks.py`. Check 5 is [Ivić and others (2014)](https://hrcak.srce.hr/file/187398), section 5, read from Figure 16 to about 5 %. Its text gives a firing line 24.442 m above the sea; the plotted profile and the axial force balance both give 6 m, which is used here.

**Numerical error.** On 64 design cases, overbend strains were within 2.5 % of a model with a finer mesh, ten times stiffer contact and a denser position sweep, and 90 % were within about 1.5 %. Sagbend strains were within 0.6 %.

**What moves the answer.** For the example pipe on a tight 130 m stinger, at 0.296 % overbend strain: rollers at 5 to 9 m spacing give 0.32 %, a stinger 6° shorter than the pipe needs gives 0.45 %, a steel exponent of 15 or 40 gives 0.303 % or 0.290 %, and a linear elastic pipe gives only 0.254 %. Seabed stiffness has no visible effect.

## Study

The fit uses 4,000 cases and the error is measured on 1,000 more from a separate Latin hypercube design. All 5,000 converged. Stinger radius, tension, weights and end stiffness follow from the sampled ratios, so every case is a lay configuration that can exist.

| Sampled quantity | From | To |
| --- | ---: | ---: |
| Steel outer diameter D | 0.2191 m | 0.9144 m |
| D/t | 15 | 40 |
| Specified minimum yield strength | 360 MPa | 485 MPa |
| Submerged pipe weight over steel weight in air | 0.15 | 1.5 |
| Firing line above seabed: water depth plus height above sea | 40 m | 1000 m |
| D/(2R), stinger radius R | 0.05 % | 0.25 % |
| D*w/(2H), horizontal tension H | 0.02 % | 0.15 % |
| Rigid structure length over D | 4 | 25 |
| Submerged structure weight over H | 0.01 | 0.3 |
| EI/(k*D), end rotational stiffness k | 0.05 | 5 |

Table 4. Validity range. Three more limits apply: lift-off angle up to 75°, pipe supported on the stinger over at least 2.5 bending lengths `√(EI/T)`, and end flexibility `EI/k` up to 1.5 times half the structure length.

**Outside this range the surrogate refuses and gives the reason.** It also refuses a limited stinger length, discrete rollers, a separate weight in air, another seabed stiffness or another steel curve, because none of these were sampled. The direct model accepts them.

Raw tables stay out of the repository. `surrogate.json` records their SHA-256, seeds, counts, solver source digest and package versions. To regenerate them and refit:

```sh
uv run python -m digitalmodel examples/workflows/slay-ils-screening/study.yml
```

### Held-out error

| | Overbend | Sagbend |
| --- | ---: | ---: |
| Fitted up to strain | 0.6 % | 0.4 % |
| Polynomial degree, terms | 3, 165 | 4, 330 |
| Held-out cases in range | 761 | 946 |
| RMS error | 1.3 % | 0.8 % |
| 95 % of cases within | 2.3 % | 1.6 % |
| Worst under-prediction | 10.7 % | 4.8 % |
| Worst over-prediction | 6.4 % | 7.5 % |
| Upper-estimate factor | 1.049 | 1.020 |
| Cases covered by the upper estimate | 99.1 % | 98.8 % |
| RMS error, end equations alone | 7.9 % | 12.0 % |
| RMS error, gradient boosting | 1.2 % | 1.1 % |

Table 5. Error against the beam model on cases that no fitting choice used.

**Scope of the original study.** The bundled fit compared bending strain alone
with the static overbend limit. It accepted 1 of 465 cases above that limit,
rejected or refused 25 of 527 below it and excluded 8 cases with very flexible
ends. Those counts do not establish the pass rate for total strain. New training
runs add axial strain to both solved and predicted bending strains before
classifying the held-out cases.

**Why a polynomial.** Gradient boosting is slightly better in the overbend and slightly worse in the sagbend, but the polynomial can be read, checked by hand and run without a model file format. The inputs with most influence on the correction are `end_strain_over_yield`, `lift_off_over_top_strain`, `bending_length_over_arc` in the overbend and `bending_length_over_suspended`, `lift_off_angle`, `end_strain_over_yield` in the sagbend.

![Surrogate against beam model on held-out cases](slay-ils/held-out-parity.png)

Figure 2. Held-out cases whose predicted strain is inside the fitted range. Table 5 selects on beam model strain, so its overbend count differs by one. The line is perfect agreement.

## Not covered

- Vessel motion, waves, current and fatigue. Dynamic analysis is a user-supplied factor only.
- Reversed plastic strain, reeling history, weld or field-joint strain concentration, ovalisation and collapse under bending.
- A structure body taller or wider than the pipe, its centre of gravity above the pipe, and rotation about the pipe axis.
- Friction, and tension change while the structure passes the tensioner.
- A net buoyant structure.
- Roller contact is a point load. The study uses a continuous stinger, so roller peaks need the direct model with `roller_spacing_m`.
