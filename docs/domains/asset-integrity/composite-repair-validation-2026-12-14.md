# Composite repair category checks

The [campaign](../../../examples/workflows/ffs-campaign-demo/input.yml) produces
two REPAIR verdicts from the measured walls. The ISO 24817 / ASME PCC-2
category examples below check how `composite_repair` handles those verdicts.

## Revision history

| Revision | Date | Change and reason |
|---|---|---|
| 1 | 2026-12-14 | Compare two synthetic repair cases with published defect categories for #2185. |

## Category comparison

Simon Frost, [Codes and standards for composite repair systems](https://www.compositerepair.org/wp-content/uploads/2014/10/Simon-Frost-2011.pdf#page=7),
slide 7, describes the ISO/TS 24817 and ASME PCC-2 distinction between
arrested external loss with an intact wall and continuing degradation
expected to penetrate the wall during repair service.

Both synthetic pipes carry oil at a screening pressure of 1,500 psi and
120 °F. Each has 0.240 in minimum remaining wall against 0.250 in required.
The first case assumes an engineered repair arrests external corrosion.
The second assumes internal loss continues at 0.025 in/yr. Over ten years
that would remove 0.250 in, so the input flags future penetration.
Neither case has a current leak or a separate axial load.

| Case | Published category for this condition | Calculated category | Local candidates | Local exclusions | Follow-up after repair (yr) |
|---|---|---|---|---|---:|
| PIPE-03, external loss | Type A | Type A | C, D | A, B, E | 3 |
| PIPE-04, projected penetration | Type B | Type B | A | B, C, D, E | 5 |

Both categories agree with the published descriptions. The **local**
screen retains pressure reinforcement candidates for PIPE-03 and only
the sealing candidate for PIPE-04. It uses half the supplied repair life,
giving 6 / 2 = 3 yr and 10 / 2 = 5 yr, with zero difference from the
calculated follow-ups. Both as-found inspection intervals remain zero.
The other three components receive no repair recommendation.

[The campaign tests](../../../tests/asset_integrity/test_ffs_campaign.py)
check exact category, candidate and exclusion sets, interval values and
removal of the recommendation when the thin spot is cleared. Run
`python -m pytest tests/asset_integrity/test_ffs_campaign.py`.

## Limits

Only the defect categories have an external comparator. Letters A–E
for candidates, service filters and inspection fractions belong to this
selector. No edition-specific design class, laminate sizing, leak sealing
capacity or allowable operating pressure is qualified by these checks.
Engineering review and repair system qualification remain necessary.
