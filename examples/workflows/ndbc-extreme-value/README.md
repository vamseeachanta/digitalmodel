# Extreme wave heights from a public NDBC record

The example fits two extreme-value models to the annual maxima of significant wave
height at NDBC station 42019 and gives the 10, 50 and 100 year return levels.

**The result is for screening only.** The fit uses 11 annual maxima. That is fewer
than the 15 below which maximum-likelihood GEV fits can be unstable, so the shape of
the upper tail is not established. The levels are not design values.

| Return period (years) | Gumbel (m) | GEV (m) | Probability of at least one exceedance in 25 years |
| --- | --- | --- | --- |
| 10 | 6.8 | 7.0 | 92.8 % |
| 50 | 8.3 | 9.3 | 39.7 % |
| 100 | 8.9 | 10.4 | 22.2 % |

Table 1. Return levels of significant wave height. The two models differ by 1.5 m at
100 years, which shows how much the answer depends on the assumed tail.

## Run

```bash
uv run python examples/workflows/ndbc-extreme-value/run.py
```

The script writes `results/ndbc_extreme_value_summary.json` and
`results/return_levels.png`. It needs no network and no licensed software.

## Data

The input is `examples/data/jackup_screening/ndbc_annual_maxima.txt`, a reduced
extract of the public NDBC archives for 2005 to 2024. The script checks the SHA-256
digests in `manifest.json` before it reads the file. A year is used when both wave
height and wind speed were observed on at least 330 days. This rule is illustrative.
It does not show that a year is complete, and it can exclude years with large storms.

The extract holds no wave periods, so the example gives no height-period contour.

## Method

- Gumbel: method of moments, from the
  [NIST/SEMATECH e-Handbook](https://www.itl.nist.gov/div898/handbook/eda/section3/eda366g.htm).
- GEV: maximum likelihood, with the references in
  `src/digitalmodel/hydrodynamics/extreme_value.py`.
- Probability of at least one exceedance:
  [USACE EM 1110-2-1415](https://www.publications.usace.army.mil/Portals/76/Publications/EngineerManuals/EM_1110-2-1415.pdf),
  1993, paragraph 3-5. The 25-year life is an illustrative assumption, not a
  site-specific design input.

Both models assume independent years with the same climate. The plot shows the two
fitted curves only. The observed maxima are left out because plotting them needs a
plotting-position formula, and this example has no checked source for one.
