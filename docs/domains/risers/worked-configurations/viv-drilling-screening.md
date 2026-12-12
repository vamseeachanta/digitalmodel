# Worked VIV screening: generic 1524 m drilling riser

Issue 3952, first slice. The existing router `digitalmodel.viv_screening.workflow.router` screens a
generic 1524 m line for three current profiles and three tensions. The case is synthetic and is not an
actual drilling riser. A uniform effective tension of 1200000 N is applied over the full
1524 m; the along-length change of effective tension by submerged weight is not modelled. The
submerged weight is not established: the 180 kg/m input includes added mass, which carries no
weight, and steel, contents and buoyancy masses are not supplied. This idealisation therefore does not
represent a top-tensioned drilling riser stack-up; it illustrates the screening arithmetic only. The uniform effective tension
stands in for top tension in the issue's sensitivity. No regional metocean claim is made. The TTR and
straight SCR-section cases of issue 3952 are not part of this slice.

![Elevation, current profiles and mode-shape envelope](figures/viv-drilling-1524m.svg)

| Input | Value | Unit | Status | Source |
| --- | --- | --- | --- | --- |
| Length | 1524.0 | m | assumed | issue 3952 scope |
| Outer diameter | 0.2731 | m | assumed | riser-viv-screening example |
| Inner diameter | 0.2287 | m | assumed | riser-viv-screening example |
| Young's modulus | 2.07e+11 | Pa | assumed | riser-viv-screening example |
| Mass per length incl. added mass | 180.0 | kg/m | assumed | riser-viv-screening example |
| Base effective tension (uniform) | 1200000 | N | assumed | existing workflow test value |
| Tension factors | 0.8, 1.0, 1.2 | 1 | assumed | issue 3952 sensitivity |
| Boundary | pinned_pinned | - | assumed | riser-viv-screening example |
| Kinematic viscosity | 1.19e-06 | m2/s | assumed | riser-viv-screening example |
| Mass ratio; damping ratio | 1.8; 0.01 | 1 | assumed | riser-viv-screening example |
| Modes checked | 40 | count | assumed | sized so that check T4 closes |
| Unit modal stress | not supplied | MPa | - | no basis for this case |

Table 1. Structural and environmental inputs; every value is copied into `examples/workflows/riser-worked-configurations/viv-drilling-1524m.yml`.

| Profile | Depth: speed pairs | Status |
| --- | --- | --- |
| uniform | 0 m: 0.25 m/s; 1524 m: 0.25 m/s | assumed |
| linearly_sheared | 0 m: 0.25 m/s; 1524 m: 0.05 m/s | assumed |
| slab | 0 m: 0.25 m/s; 300 m: 0.25 m/s; 301 m: 0.05 m/s; 1524 m: 0.05 m/s | assumed |

Table 2. Generic current profiles.

## Lock-in criterion

Cross-flow (CF) lock-in is flagged when the reduced-velocity envelope `[Vr_lo, Vr_hi]`, with
`Vr = U/(f_n D)` evaluated at the profile minimum and maximum speeds, intersects the inclusive band
[4.0, 8.0]; in-line (IL) lock-in uses the inclusive band [1.0, 3.5]. These are the bands as implemented
(`CF_LOCK_IN_VR`, `IL_LOCK_IN_VR` at `src/digitalmodel/viv_screening/workflow.py:23-24`; intersection at `src/digitalmodel/viv_screening/workflow.py:69-75`
and `src/digitalmodel/viv_screening/workflow.py:89-90`). The workflow associates them with DNV-RP-C205 (2019) Sec 9; they are
implemented screening criteria, not independently qualified clause limits. Escalation reasons T1 to T5
are at `src/digitalmodel/viv_screening/workflow.py:119-144`.

The router reduces each profile to its minimum and maximum speed. The linearly sheared and slab profiles
share the envelope 0.05-0.25 m/s and therefore give identical screening results; spatial forcing and
mode-shape weighting are not resolved by this workflow.

| Profile | Tension (N) | Envelope (m/s) | Status | CF modes | IL modes | Excited count | Highest excited mode | Its f_n (Hz) | Escalation |
| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |
| uniform | 960000 | 0.25-0.25 | escalate | 5-9 | 11-35 | 30 | 35 | 0.9015 | T1; T2; T3 |
| uniform | 1200000 | 0.25-0.25 | escalate | 5-8 | 10-32 | 27 | 32 | 0.9008 | T1; T2; T3 |
| uniform | 1440000 | 0.25-0.25 | escalate | 4-7 | 9-30 | 26 | 30 | 0.9133 | T1; T2; T3 |
| linearly_sheared | 960000 | 0.05-0.25 | escalate | 1-9 | 3-35 | 35 | 35 | 0.9015 | T1; T2; T3 |
| linearly_sheared | 1200000 | 0.05-0.25 | escalate | 1-8 | 2-32 | 32 | 32 | 0.9008 | T1; T2; T3 |
| linearly_sheared | 1440000 | 0.05-0.25 | escalate | 1-7 | 2-30 | 30 | 30 | 0.9133 | T1; T2; T3 |
| slab | 960000 | 0.05-0.25 | escalate | 1-9 | 3-35 | 35 | 35 | 0.9015 | T1; T2; T3 |
| slab | 1200000 | 0.05-0.25 | escalate | 1-8 | 2-32 | 32 | 32 | 0.9008 | T1; T2; T3 |
| slab | 1440000 | 0.05-0.25 | escalate | 1-7 | 2-30 | 30 | 30 | 0.9133 | T1; T2; T3 |

Table 3. Screening results per variant; excited means CF or IL lock-in.

Escalation reasons as returned: T1: lock-in requires unit_modal_stress_MPa; T2: cross-flow A/D exceeds 0.8 screening confidence limit; T3: three or more unique modes locked in (CF and IL combined). Every variant escalates; the
workflow names a SHEAR7/VIVANA-class detailed analysis as the next step. Modal coverage check T4 is
absent in every variant because the last checked mode has `Vr_hi` below 1.

| Mode | f_n beam (Hz) | f_n string (Hz) | Vr uniform | Flags | Vr linearly_sheared / slab | Flags |
| --- | --- | --- | --- | --- | --- | --- |
| 1 | 0.0268 | 0.0268 | 34.171-34.171 | - | 6.834-34.171 | CF |
| 2 | 0.0536 | 0.0536 | 17.083-17.083 | - | 3.417-17.083 | CF/IL |
| 3 | 0.0804 | 0.0804 | 11.386-11.386 | - | 2.277-11.386 | CF/IL |
| 4 | 0.1072 | 0.1072 | 8.536-8.536 | - | 1.707-8.536 | CF/IL |
| 5 | 0.1341 | 0.1339 | 6.826-6.826 | CF | 1.365-6.826 | CF/IL |
| 6 | 0.1610 | 0.1607 | 5.685-5.685 | CF | 1.137-5.685 | CF/IL |
| 7 | 0.1880 | 0.1875 | 4.870-4.870 | CF | 0.974-4.870 | CF/IL |
| 8 | 0.2150 | 0.2143 | 4.258-4.258 | CF | 0.852-4.258 | CF/IL |
| 9 | 0.2421 | 0.2411 | 3.781-3.781 | - | 0.756-3.781 | IL |
| 10 | 0.2692 | 0.2679 | 3.400-3.400 | IL | 0.680-3.400 | IL |
| 11 | 0.2965 | 0.2947 | 3.088-3.088 | IL | 0.618-3.088 | IL |
| 12 | 0.3238 | 0.3215 | 2.827-2.827 | IL | 0.565-2.827 | IL |
| 13 | 0.3512 | 0.3482 | 2.606-2.606 | IL | 0.521-2.606 | IL |
| 14 | 0.3788 | 0.3750 | 2.417-2.417 | IL | 0.483-2.417 | IL |
| 15 | 0.4064 | 0.4018 | 2.253-2.253 | IL | 0.451-2.253 | IL |
| 16 | 0.4342 | 0.4286 | 2.109-2.109 | IL | 0.422-2.109 | IL |
| 17 | 0.4620 | 0.4554 | 1.981-1.981 | IL | 0.396-1.981 | IL |
| 18 | 0.4901 | 0.4822 | 1.868-1.868 | IL | 0.374-1.868 | IL |
| 19 | 0.5182 | 0.5090 | 1.766-1.766 | IL | 0.353-1.766 | IL |
| 20 | 0.5465 | 0.5358 | 1.675-1.675 | IL | 0.335-1.675 | IL |
| 21 | 0.5750 | 0.5625 | 1.592-1.592 | IL | 0.318-1.592 | IL |
| 22 | 0.6037 | 0.5893 | 1.516-1.516 | IL | 0.303-1.516 | IL |
| 23 | 0.6325 | 0.6161 | 1.447-1.447 | IL | 0.289-1.447 | IL |
| 24 | 0.6615 | 0.6429 | 1.384-1.384 | IL | 0.277-1.384 | IL |
| 25 | 0.6907 | 0.6697 | 1.325-1.325 | IL | 0.265-1.325 | IL |
| 26 | 0.7200 | 0.6965 | 1.271-1.271 | IL | 0.254-1.271 | IL |
| 27 | 0.7496 | 0.7233 | 1.221-1.221 | IL | 0.244-1.221 | IL |
| 28 | 0.7794 | 0.7501 | 1.175-1.175 | IL | 0.235-1.175 | IL |
| 29 | 0.8094 | 0.7769 | 1.131-1.131 | IL | 0.226-1.131 | IL |
| 30 | 0.8396 | 0.8036 | 1.090-1.090 | IL | 0.218-1.090 | IL |
| 31 | 0.8701 | 0.8304 | 1.052-1.052 | IL | 0.210-1.052 | IL |
| 32 | 0.9008 | 0.8572 | 1.016-1.016 | IL | 0.203-1.016 | IL |
| 33 | 0.9317 | 0.8840 | 0.983-0.983 | - | 0.197-0.983 | - |

Table 4. Per-mode results at base tension for modes 1-33; higher modes have Vr_hi below 1 for every profile. All 40 modes are in the JSON.

## Comparators

The pinned-pinned tensioned-beam closed form `f_n = n/(2L) sqrt(T/m + (n pi/L)^2 EI/m)` is evaluated with
`math` only and compared with the workflow frequency for every mode; criterion: relative difference
<= 1e-6. The tensioned-string frequency `f_n = n/(2L) sqrt(T/m)` is compared for string-dominated modes,
defined here (assumed classification) as `(n pi/L)^2 EI/T < 0.1`; the beam-to-string
ratio is reported without a pass limit.

| Profile | Tension factor | Max beam relative difference | Status | String-dominated modes | Beam/string ratio |
| --- | --- | --- | --- | --- | --- |
| uniform | 0.8 | 4.49e-12 | pass | 1-28 | 1.00006-1.04866 |
| uniform | 1.0 | 3.59e-12 | pass | 1-31 | 1.00005-1.04774 |
| uniform | 1.2 | 4.82e-12 | pass | 1-34 | 1.00004-1.04785 |
| linearly_sheared | 0.8 | 4.49e-12 | pass | 1-28 | 1.00006-1.04866 |
| linearly_sheared | 1.0 | 3.59e-12 | pass | 1-31 | 1.00005-1.04774 |
| linearly_sheared | 1.2 | 4.82e-12 | pass | 1-34 | 1.00004-1.04785 |
| slab | 0.8 | 4.49e-12 | pass | 1-28 | 1.00006-1.04866 |
| slab | 1.0 | 3.59e-12 | pass | 1-31 | 1.00005-1.04774 |
| slab | 1.2 | 4.82e-12 | pass | 1-34 | 1.00004-1.04785 |

Table 5. Independent comparators per variant.

## Sensitivity

| Profile | Tension factor | Excited count | Change (%) | Highest excited f_n (Hz) | Change (%) |
| --- | --- | --- | --- | --- | --- |
| uniform | 0.8 | 30 | +11.11 | 0.9015 | +0.09 |
| uniform | 1.0 | 27 | base | 0.9008 | base |
| uniform | 1.2 | 26 | -3.70 | 0.9133 | +1.39 |
| linearly_sheared | 0.8 | 35 | +9.38 | 0.9015 | +0.09 |
| linearly_sheared | 1.0 | 32 | base | 0.9008 | base |
| linearly_sheared | 1.2 | 30 | -6.25 | 0.9133 | +1.39 |
| slab | 0.8 | 35 | +9.38 | 0.9015 | +0.09 |
| slab | 1.0 | 32 | base | 0.9008 | base |
| slab | 1.2 | 30 | -6.25 | 0.9133 | +1.39 |

Table 6. Tension sensitivity against the base tension of the same profile.

The highest excited mode is always IL-locked near the lower edge of the IL band, `Vr = 1.0`, so its frequency is
bounded by `U_max/D` = 0.25/0.2731 = 0.9154 Hz for every tension; tension changes
move it only by the discrete mode spacing. The excited-mode count changes because the mode spacing scales
with `sqrt(T)`.

## Fatigue

Fatigue damage from VIV is not established. No unit modal stress basis exists for this case, so the
workflow escalates (T1) and suppresses damage and life (`src/digitalmodel/viv_screening/workflow.py:43`); the S-N
selection in the input is therefore not used and no S-N curve result is reported.

## Limitations

- Uniform beam, uniform effective tension and pinned ends; no riser stack-up, buoyancy or tensioner model.
- Envelope screening only; no response amplitude along the line and no in-line damage.
- Synthetic inputs; no corpus or measurement validation.

## Reproduce

```bash
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_viv_worked_configurations.py
PYTHONPATH=src uv run python scripts/riser_capability/build_riser_viv_worked_configurations.py --check
PYTHONPATH=src uv run python -m pytest tests/riser_capability/test_riser_viv_worked_configurations.py -q
```

## Run-it-yourself prompt

> Read `examples/workflows/riser-worked-configurations/viv-drilling-1524m.yml` and `scripts/riser_capability/build_riser_viv_worked_configurations.py`. Change one assumed input (for example a current
> speed or `effective_tension_N`), rerun the builder, and explain from Tables 3 and 6 how the excited
> modes, highest excited frequency and escalation reasons move. State every result as a screening
> outcome bound to the reduced-velocity bands at `src/digitalmodel/viv_screening/workflow.py:23-24`.
