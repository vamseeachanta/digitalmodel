# Weight-control register

Module: `src/digitalmodel/naval_architecture/weight_control.py` (issue #4928, gap rank 4 in `docs/research/open-naval-architecture-tools-2026-12.md`).
Tests: `tests/naval_architecture/test_weight_control.py`.

The register holds weight records with a group code, mass, VCG, LCG, TCG, status and revision. It rolls them up by group with status margins, tracks growth by revision, compares the result with an inclined lightship and exports a loading condition for the `vessel_stability_screening` workflow.

## Data model

| Field | Meaning |
|---|---|
| `item_id` | Item key. Entering the same key at a later revision supersedes the earlier record. |
| `group_code` | SWBS code (three digits, groups 100–700) or SFI code (main groups 1–8, for example `2.11`). The leading digit sets the roll-up group. |
| `status` | `estimated`, `calculated` or `weighed`. |
| `mass_t`, `vcg_m`, `lcg_m`, `tcg_m` | t; m above baseline, from AP positive forward, from centreline positive to starboard. |
| `revision` | Revision label. Order is first appearance unless given. |
| `removed` | `yes` drops the item from that revision onwards. |
| `length_m`, `breadth_m`, `height_m` | Optional uniform-cuboid size for the item's own inertia; zero gives a point mass. |

*Table 1. Register columns (CSV header and XLSX `register` sheet).*

## Method

Margins come from a caller-supplied `MarginPolicy`, one entry per status: a weight fraction `f` added at the item centre and a VCG allowance `dz`. No margin values are built in; they come from the contract, the design stage or the owner's weight-control policy.

| Quantity | Formula |
|---|---|
| Margin | `m * f` |
| Margined weight | `m * (1 + f)` at LCG, TCG and `VCG + dz` |
| Group or total centre | first moment / margined weight |
| Radii of gyration | `gyradius_from_mass_distribution` on the margined items, about their common centre |
| Unaccounted weight | `W_inclined - W_register` |
| Unaccounted centre | `(W_inclined * VCG_inclined - W_register * VCG_register) / unaccounted` (same for LCG) |

*Table 2. Roll-up and lightship-check arithmetic.*

The lightship check compares the bare register (no margins) by default, since margins are allowances and not weight aboard. The inclining result reports no TCG, so the check covers VCG and LCG only.

## Export

`to_loading_condition(rollup, name, deadweight)` builds a `LoadingCondition` from the margined lightship (one item, or one item per group with `by_group=True`) plus deadweight `WeightItem`s, which carry any free-surface moments. The lightship is exported as solid; each deadweight item needs `contents` or a free-surface moment, otherwise the stability screen returns `not_evaluated`. `loading_condition_config(condition)` returns the `loading_condition` mapping of a `vessel_stability_screening` config. The stability screen is upright and reads no TCG; list from the total TCG is checked separately.

## Validation

| Check | Reference | Result |
|---|---|---|
| Roll-up, margins and moments | Four-item SWBS register, hand-checked in the test module docstring | 630 t margined, VCG 4.4825 m, LCG 44.3651 m match to 1e-7 m |
| Radii of gyration | Two 50 t points at ±5 m; 12 × 6 × 3 m uniform cuboid | kxx = 5 m; cuboid radii equal `sqrt((b² + h²)/12)` and cyclic forms |
| Growth history | Three revisions with a re-weigh, an addition and a removal, hand-checked | Totals, deltas and mass by status match |
| Lightship check | Series 60 inclining, OpenNAOE *Hydrostatics and Stability* ch. 10, Example 10.5 (2850.02 t, VCG 6.852 m, LCG 57.58 m) against a 2800 t register | 50.02 t unaccounted at VCG 9.7628 m, LCG 62.0582 m, equal to the hand moment balance |
| Round trip | Register → loading condition → `vessel_stability_screening` router on the box-barge golden fixture | Displacement 8200 t, KG 4.9024 m and GM fluid 5.3809 m equal the fixture values; the screen's displacement and KG equal the exported condition to 1e-12 relative |

*Table 3. Validation cases, all in the pull-request test set (under 1 s).*

## Limits

- Margins are applied per item by status only. Acquisition, service-life and KG margins held as separate lump items are entered as register records.
- Products of inertia and the inertia of liquids in tanks are not included in the radii.
- SWBS groups 800 and 900 (engineering and assembly services) carry no weight and are rejected.
