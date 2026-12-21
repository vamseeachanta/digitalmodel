# Slow drift: choosing the method and its settings

**Use full QTFs in shallow water, in spread seas, and wherever the drift periods that matter are short. Use Newman's approximation for deep water with long drift periods and waves from one direction.** If unsure, run both once and compare.

## Which method

| Situation | Method | Why |
|---|---|---|
| Deep water, long mooring periods, long-crested waves | `newman` | Only nearly equal wave periods matter, and there the mean drift QTFs are a good stand-in |
| Shallow water: jetty, CALM or turret near shore | `full_qtf` | The approximation can be poor in shallow water |
| Waves spread over directions, or crossing seas | `full_qtf` | Newman uses pairs with equal directions only |
| Stiff moorings, or response at short drift periods | `full_qtf` | The pairs that matter are far apart, where the approximation is weakest |
| Sum-frequency loads | Full QTFs always | Newman has no equivalent |

The first three rows follow the OrcaFlex help, [Wave drift and sum frequency loads](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Vesseltheory,Wavedriftandsumfrequencyloads.htm). The help gives no numerical limits for "shallow" or "spread", so record the comparison that supports Newman's approximation when you use it.

Newman is faster. In Orcina's shallow-water tanker example (L07) it cut the dynamic run time by 75 %, but yaw moved away from the full-QTF result.

## Settings in the typed spec

On the vessel type, under `wave_drift`:

| Setting | Meaning |
|---|---|
| `method` | `newman` or `full_qtf` |
| `cutoff_period` | Full QTFs only: drift load at shorter difference periods is left out (s) |
| `full_qtfs` | The table, if it is not already in the draught's `WaveDrift` data. Give one triangle of period pairs or all of them |
| `draught` | One draught by name; leave out for all |

On the vessel, under `slow_drift`:

| Setting | Meaning |
|---|---|
| `drift_load`, `drift_damping`, `manoeuvring_load` | Effects to include. All are on by default |
| `calculation_mode` | `Filtering`, or `QTF modification` if a long slender hull shows unrealistic roll |
| `motion_treated_as` | Mixed by default; low or wave frequency only, if that is all the vessel does |
| `dividing_period` | Longer motion counts as slow drift, shorter as wave motion (s) |

The vessel needs a calculated primary motion. The generator stops with a message if a setting would have no effect or the QTF data are missing.

## Choosing the periods

1. Find the mooring's natural periods from a modal analysis or a decay run.
2. Put `dividing_period` between the longest wave period and the shortest mooring period that slow drift excites.
3. Put `cutoff_period` at or above `dividing_period`, so that the drift load kept acts on the low-frequency motion.
4. Limit the diffraction run in the same way: difference frequencies only, equal directions only unless the sea is spread, and `max_frequency` = 2 pi / `cutoff_period`. Short difference periods that OrcaFlex drops need not be computed.

## Example

[shallow_tanker_full_qtf](examples/modular/typed/shallow_tanker_full_qtf/spec.yml) shows every setting. Its drift QTFs are invented, so use it for the layout only.

## Limits

- Files with full QTFs have not been loaded in OrcaFlex yet. All models held here use Newman's approximation, so the option name `Full QTFs` and the place of the table in the `WaveDrift` data are taken from the OrcaFlex help and from the sum-frequency table, which has the same columns. Check both on the first licensed load.
- The floating wind model type (`fowt`) still leaves wave drift out. It has no first-order load RAOs or QTF input.
- Wave drift damping is a correction for slow motion in waves. It does not replace damping from current, hull friction or moorings.
