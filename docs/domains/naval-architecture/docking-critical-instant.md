# Docking critical instant, section float-out and float-in (#5868)

**At the critical instant the ship's righting moment is (W − P)·KM − W·KG − FSM. Both textbook methods for the virtual loss of GM give that same moment.** `naval_architecture.docking_critical_instant` computes the keel-block upthrust P, the draught at which the keel touches the blocks along its length, the effective GM by both methods, and the largest arrival trim for a given minimum GM. It also gives the dock's own GM at the critical draught, the block reaction and GM of a hull section during float-out or float-in, and the free-surface moment of tanks under ballasting. Hand calculations for the examples attributed to Barrass give P = 60 t, GM 1.425 m (method 1) and 1.439 m (method 2); maximum trim 1.2 m. No acceptance limit is established: the minimum GM at the critical instant comes from the dock's rules or operating manual and is a caller input.

## Relations

| Quantity | Relation | Function |
|---|---|---|
| Upthrust at the critical instant | P = MCTC · t(cm) / l, l = LCF to after block | `critical_instant_upthrust` |
| Method 1, virtual loss of GM | P · KM / W | `virtual_gm` |
| Method 2, virtual rise of G | (P·KG + FSM)/(W − P) above the actual G | `virtual_gm` |
| Righting moment per radian | W · GM₁ = (W − P) · GM₂ = (W − P)·KM − W·KG − FSM | `virtual_gm` |
| Draught at the critical instant | T_aft − P/(100·TPC) − t · LCF/L | `critical_instant` |
| Largest arrival trim | P boundary = (GM₀ − max(0, GM_min))·W/KM, t = P·l/(100·MCTC) | `max_trim_for_critical_gm` |
| Dock's own GM | Dock boxes at draft = pontoon + blocks + T_crit, P at block top | `dock_at_critical_instant` |
| Section on blocks | P = W − ρ·L·B·h, lift-off at h = W/(ρ·L·B) | `section_on_blocks` |
| Slack-tank free surface | ρ·l·b³/12 for 0 < fill < 1, zero when empty or pressed up | `ballasting_free_surface_moment` |

Table 1. Relations and functions. MCTC in t·m/cm and TPC in t/cm, as tabulated in ship hydrostatics.

The block forces are internal to the dock-plus-ship system. The dock's own moment (with P at the block top) plus the ship's virtual moment therefore equals the system moment of `floating_dock_screen.dock_stage`. A test confirms this at three drafts.

For P > 0, GM₁ ≤ GM₂ holds when the righting moment is nonnegative; with a negative moment the order reverses (W 6000 t, KG 6.0 m, KM 7.5 m and an 8 m trim give P 1600 t, moment 4400 × 7.5 − 6000 × 6.0 = −3000 t·m/rad, GM₁ −0.500 m and GM₂ −0.682 m). `critical_instant` therefore passes a ship only when the righting moment is positive and at least W · `gm_limit_m`, that is method-1 GM at or above the limit, comparing the common moment and not two separately rounded GM values. The comparison is exact: integers and fractions are exact, floats use their shortest decimals and P is not rounded before the two large moments are subtracted, so W 6000 t, KG 5 m, KM 5.25 m, P 2000/7 t (moment 0) fails a zero limit and KG 4.75 m, KM 5.5 m, P 6000/11 t (moment 1500 = 6000 × 0.25) passes a 0.25 m limit. This screen requires positive effective GM at the critical instant, so a neutral ship fails. Without a limit, `passes` is None. Compare righting moments, not GM values, when results from the two methods are set side by side.

## Checks

| Check | Comparator class | Input | Expected | Computed |
|---|---|---|---|---|
| Upthrust | hand calculation | W 6000 t, t 0.3 m, MCTC 90 t·m/cm, LCF 45 m, KM 7.5 m, KG 6.0 m | 60 t | 60.000 t |
| Effective GM, method 1 | hand calculation | as above | 1.425 m | 1.425 m |
| Effective GM, method 2 | hand calculation | as above | 1.439 m | 1.439 m |
| Maximum trim, method 1 | hand calculation | W 3000 t, KM 6.0 m, KG 5.5 m, MCTC 40 t·m/cm, LCF 48 m from AP, GM_min 0.3 m | 1.2 m (method 2 gives 1.263 m) | 1.200 m |
| Upthrust, box ship | closed-form (wall-sided trimmed equilibrium) | L 100 m, B 20 m, T 5 m, KG 6 m, t 0.1 to 1.0 m | statics | within the tan²θ term |
| Critical draught, box ship | closed-form (ρ·L·B·T_c = W − P) | as above | exact | exact |
| Righting moment on the keel | closed-form (wall-sided heel at 0.5°) | L 60 m, B 16 m, W 3000 t, T_c 2.6 m | statics | within 1e-4 |
| Dock + ship moment | closed-form (`dock_stage`) | 200 m × 40 m dock, 150 m × 28 m box ship | system moment | exact |

Table 2. Checks in `tests/naval_architecture/test_docking_critical_instant.py`.

Direct source verification is **not established** for Barrass, *Ship Stability for Masters and Mates*, 6th ed., ch. 35, or Rawson and Tupper, *Basic Ship Theory*. The chapter texts and printed answers were unavailable. The combined draught correction follows from parallel rise and rotation about the centre of flotation. The buoyancy, weight moment and rectangular free-surface relations agree with the repository’s [hydrostatics](../../../tests/fixtures/test_vectors/naval_architecture/en400_hydrostatics.yaml) and [stability](../../../tests/fixtures/test_vectors/naval_architecture/en400_stability.yaml) records for USNA EN400, Summer 2020, chapters 2–4.

## Worked example (synthetic, generic inputs)

A 12,000 t ship, KG 9.0 m, trimmed 1.0 m by the stern (draught aft 6.5 m), lands on 1.5 m blocks. Its MCTC is 180 t·m/cm, TPC 43 t/cm, LCF 72 m from the after perpendicular, length 150 m, and KM at the critical draught 11.2 m. Run `python examples/naval_architecture/docking_critical_instant.py`.

| Quantity | Value |
|---|---|
| P | 250.0 t |
| Draught at the critical instant | 5.962 m |
| GM initial / method 1 / method 2 | 2.200 / 1.967 / 2.009 m |
| Ship righting moment | 23,600 t·m/rad |
| Dock draft, ballast, dock GM (FSM 4,000 t·m) | 11.462 m, 36,787 t, 13.224 m |

Table 3. Synthetic docking at the critical instant. The 1 m ballast KG is illustrative. Seawater ballast of 36,787 t is 35,890 m³ at 1.025 t/m³; filling the whole 32,000 m³ pontoon and the lowest 3,890 m³ of the walls places its KG at 2.349 m or higher, so the 13.224 m dock GM is correct for the stated KG but overstates the GM of that water ballast.

For the illustrative 1.0 m GM limit, the trim boundary is 36/7 m. Rounding down to 5.142 m gives GM₁ = 1.0002 m. Rounding up to 5.143 m gives 0.999967 m and fails the limit.

During float-out, the reaction under a 40 m × 30 m, 4,920 t section (KG 8.0 m) falls linearly from 4,920 t dry to zero at a 4.0 m water depth over the keel. The free-floating GM at lift-off is 12.750 m.

## Accepted inputs

Numeric inputs accept finite Python and NumPy integers and floats, and `Fraction`. Integers and fractions retain their exact values. Floats use the shortest round-tripping decimal at their own precision. Nonnumeric values, booleans, dates, durations, complex numbers, `Decimal`, NaN and infinities raise `ValueError`. So do inputs and results outside float range, including nonzero values that round to zero. An omitted GM limit or ship moment may be `None`. An empty tank list gives zero free-surface moment.

The exact block upthrust must be below the displacement for virtual GM. The critical draught must be positive. `max_trim_for_critical_gm` rounds down as needed to meet a positive limit or stay strictly above zero GM for a nonpositive limit. A zero return means no positive trim qualifies. Check the arrival draught and the untrimmed condition separately.

## Not covered

The screen does not establish block crushing or the distribution of P along the keel, side-block and shore loads, hull or dock longitudinal bending, wind heel, or trim of the dock. KM at the critical draught comes from the caller, except for box bodies. `max_trim_for_critical_gm` holds KM fixed. KM changes with the draught reduction P/(100·TPC) in metres, and the fixed value can err either way. For the 100 m × 20 m box at a 1 m trim, T falls from 5.000 m to 4.837 m and KM rises from 9.167 m to 9.310 m, so holding the initial KM understates the allowance there; a hull whose KM falls as the draught reduces is overstated.
