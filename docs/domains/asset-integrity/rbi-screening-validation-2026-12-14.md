# Qualitative RBI screening and campaign intervals

The five synthetic components in [SYNTHETIC-UT-01](../../../examples/workflows/ffs-campaign-demo/input.yml)
exercise the API RP 580 qualitative approach in `rbi_screening`. The highest
priority is PIPE-03. PIPE-02 needs three more readings now despite passing
the strength check.

## Revision history

| Revision | Date | Change and reason |
|---|---|---|
| 1 | 2026-12-14 | Check the campaign ranking, field actions and inspection limits for #2185. |

## Published comparison

J. Alderman, [Implementing API RP 580 Risk-Based Inspection](https://oaktrust.library.tamu.edu/bitstreams/6d0aa792-4ad2-49b1-a25c-b05264157134/download),
2002, slide 32, illustrates a qualitative matrix. For the two opposite
corners, the published and calculated bands agree. Cell 1A (PIPE-01) is
low and 5E (PIPE-03) is high. There are zero category mismatches in those
two comparisons. The public example supplies the category comparison only.

## Worked case

All spools have a required wall of 0.250 in in the B31.4 screen and an
allowable remaining strength factor (RSFa) of 0.90. Use the **minimum**
reading, including for local loss. For PIPE-05, the margin is
0.340 − 0.250 = 0.090 in. At 0.012 in/yr (0.3048 mm/yr), remaining life
is 7.5 yr. Its ratio to the five-year reference period is 1.5, giving
life category 4. RSF 1.0 divided by 0.90 gives strength category 1.
The worse category is 4. The rate exceeds the 0.25 mm/yr trend threshold,
so the probability proxy rises to 5. Consequence C contributes 3.
The score is 15 and the band is MEDIUM-HIGH. Half-life of 3.75 yr
governs ahead of the four-year risk cap and eight-year campaign cap.

| Rank | Component | Life (yr) | PoF × CoF | Expected score and band | Calculated score and band | RBI estimate (yr) | Next inspection (yr) |
|---:|---|---:|---|---|---|---:|---:|
| 1 | PIPE-03 | 0 | 5 × E (5) | 25 HIGH | 25 HIGH | 0 | 0 |
| 2 | PIPE-04 | 0 | 5 × D (4) | 20 HIGH | 20 HIGH | 0 | 0 |
| 3 | PIPE-05 | 7.5 | 5 × C (3) | 15 MEDIUM-HIGH | 15 MEDIUM-HIGH | 3.75 | 3.75 |
| 4 | PIPE-02 | 22 | 2 × C (3) | 6 MEDIUM | 6 MEDIUM | 6 | 0 |
| 5 | PIPE-01 | 42.5 | 1 × A (1) | 1 LOW | 1 LOW | 8 | 8 |

For PIPE-02, 11 yr half-life is capped at 8 yr by `inspection_planning`
and at 6 yr by RBI. Only two cells resolve its local loss. The sufficiency
screen requests five, leaving three to collect. The campaign records zero
for immediate field action. PIPE-01 has 21.25 yr half-life and the
campaign cap governs. Both REPAIR rows have 0.240 in minimum wall,
below the required wall, and need immediate engineering attention.

[The campaign tests](../../../tests/asset_integrity/test_ffs_campaign.py)
compare the calculated register with all five hand checks. Score and
category differences are zero. Absolute life and interval differences
are below 1e-9 yr. Reproduce with
`python -m pytest tests/asset_integrity/test_ffs_campaign.py`.

## Limits

The corrosion proxy, category cutoffs, consequence inputs, scores and
interval caps are project assumptions. The comparison establishes neither
full matrix equivalence nor quantitative API RP 581 failure probabilities.
The API 510/570/653-style planning calculation illustrates a half-life
policy. An owner must establish applicable limits for the actual equipment.
The synthetic grids check the workflow composition only.
