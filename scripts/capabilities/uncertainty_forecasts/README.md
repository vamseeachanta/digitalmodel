# Synthetic uncertainty and heading sequence

The sequence explains how evidence, forecasts and uncertainty inform a next
inspection decision. Every plotted engineering value is synthetic; no
operational decision or probability of failure is established.

## Revision history

| Revision | Date | What changed and why |
|---|---|---|
| 1 | 2026-10-22 | Add reproducible forecast comparisons and complete heading playback to expose uncertainty and missing evidence. |

## Sequence and reproduction

1. Uncertainty loop: measure → model → quantify uncertainty → decide →
   reinspect. The loop page was proposed in pull request #2882, which closed
   without merging, so no loop page exists on main and none is generated here.
2. [Fan chart](../../../docs/domains/asset-integrity/uncertainty-fan.html): one
   dated synthetic thickness record, OLS and GP predictions, a nominal 90%
   pointwise latent-trend band for each method and a 6.0 mm illustrative threshold.
3. [Range bars and matrix](../../../docs/domains/asset-integrity/uncertainty-ranges.html):
   common-input crossing years, 5th/95th percentiles and explicitly illustrative
   ordinal cells. A censored range remains censored rather than becoming a
   finite end-of-life estimate.
4. [Heading animation](../../../docs/api/installation/installation-heading-explorer.html):
   exact signed sample lookup, nulls for missing headings, a fixed wave arrow,
   deliberate playback, stage tabs and a manual slider. Other headings are not
   approved by the display.

From the repository root, with NumPy available:

```sh
python scripts/capabilities/build_uncertainty_forecasts.py
python scripts/capabilities/build_installation_heading_explorer.py
```

The first command writes both forecast pages and both manifests. The second
writes the heading page and its manifest. All HTML is standalone: inline SVG,
CSS, JavaScript where needed and embedded JSON, with no external assets. The
freshness registry rebuilds the outputs in isolation and compares bytes.
`workflow.json` records the synthetic generator, seeds and all parameters.
Manifests retain input/output SHA-256 digests, methods and plotted arrays.
The heading source uses explicit committed invented values, not a random
process, so its provenance states that a random seed is not applicable.

## Methods and worked example

All numerical scenario choices in this section come from the explicitly
synthetic `workflow.json`, revision 1. None is a literature coefficient or
engineering acceptance limit.

Input: annual readings dated 2018–2026, thickness in mm generated as
`10.0 - 0.35 * (year - 2018) + Normal(0, 0.15)`, using
`numpy.random.Generator(PCG64(2695))`. Readings are rounded to six decimals
before fitting. The display threshold is 6.0 mm and the horizon is 2050.

OLS uses `b = Sxy/Sxx`, `a = mean(y) - b*mean(x)`. For the synthetic record,
the fitted slope is approximately -0.3 mm/year and the mean-curve crossing is
2029.7. Its 5th/95th percentile crossing range is 2029.0–2030.5. The GP uses
`k(s,t) = A² exp(-(s-t)²/(2*l²))` plus independent noise variance, with
`A=2.0 mm`, `l=8.0 years`, noise standard deviation `0.15 mm` and a constant
prior mean `5.0 mm`. Its mean-curve crossing is 2034.8; the 5th percentile is
2029.3 and the 95th percentile is not crossed by 2050. Displayed years are
rounded to one decimal; arrays retain the computational precision.

The band uses the normal inverse CDF at `(1+coverage)/2` with known synthetic
noise. It concerns latent trend, not future observations or a simultaneous
path band. The line coefficient covariance follows propagation of the known
Gaussian noise through the OLS normal equations. GP conditioning uses
Cholesky solves. Crossing percentiles come from 2,048 correlated latent paths,
seed 2696, on a quarter-year grid, with linear crossing interpolation.
The empirical inverse CDF includes right-censored paths in its denominator.
Declared jitter of `1e-10 mm²` stabilizes posterior path factorization; it is
a numerical input, not reading noise. No Monte Carlo convergence claim is made.

The invented matrix rule uses mean-curve crossing minus 2026: at most 5 years
means ordinal likelihood row 3, at most 10 means row 2, otherwise row 1.
Consequence is fixed at column 2. Thus the saved OLS result occupies (3,2)
and the GP result occupies (2,2). This is a synthetic cell movement, with no
validated mapping from remaining life to likelihood. Remaining life is not
probability of failure.

Independent test example: for `x=[0,1,2,3,4]`, `y=[10,9,9,7,5]`, means are
2 and 8, `Sxx=10`, `Sxy=-12`, so slope is -1.2 and intercept 10.4. These are
hand calculations, also checked against `numpy.polyfit`. A one-point,
near-zero-noise GP returns the observation at the training point and the
constant prior far away. At thickness 8 in 2030 and 4 in 2032, a 6 threshold
crosses in 2031 by hand interpolation. The heading percentage example is
`100 * 1.5 / 2.0 = 75.0%`; a missing or zero baseline is unavailable.

## Sources and rights

- [NIST/SEMATECH e-Handbook, §4.4.3.1, Linear Least Squares Regression](https://www.itl.nist.gov/div898/handbook/pmd/section4/pmd431.htm):
  slope/intercept formulas and normal-equation basis.
- [Rasmussen and Williams, Gaussian Processes for Machine Learning (2006), chapter 2](https://gaussianprocess.org/gpml/chapters/RW2.pdf):
  equations 2.22–2.24, 2.30–2.31 and Algorithm 2.1 for Gaussian conditioning,
  latent covariance and the squared-exponential kernel.
- [OpenStax, Precalculus 2e (2021), §8.3](https://openstax.org/books/precalculus-2e/pages/8-3-polar-coordinates):
  polar-coordinate geometry already used by the heading builder.
- Issues #2695 and #2696 (2026): chart coverage, shared-input comparison,
  signed angular grid and station-keeping premise; they establish no engineering
  limit.

The public sources were opened on 2026-10-22. Only equations are implemented;
no source dataset, post text, illustration or chart design is reproduced.
The original synthetic inputs and layout use the repository MIT licence.
AI-assisted code/text and agentic regeneration are named in each footer and
manifest. Responsibility is assigned to the maintainer.

## Validation checklist and remaining limitations

- Read back generated HTML and embedded JSON; compare common record and
  threshold hashes for both forecasting methods.
- Check OLS arithmetic to six decimal places; GP interpolation, prior reversion
  and widening variance; first-crossing interpolation and censored quantiles.
- Check units, boundary, coverage, latent-band meaning, threshold, ranges,
  assumptions, provenance and forecast-skill caveats in saved pages.
- Check 25 signed heading entries per stage/size, null gaps, -15° and +15°
  band edges, unsampled headings, missing/zero baselines and the 75.0% example.
- Check stage changes, both outside-band signs, 180° and return sweep, slider,
  tabs, Play/Pause, preference changes, keyboard focus and reduced-motion
  behavior. Playback never starts automatically.
- Check phone-width layout, both themes, text alternatives and redundant
  labels; open each standalone page offline when a browser is available.
- Rebuild and compare bytes; run capability tests, freshness tests, Ruff and
  the existing public-wording scanner. No engineering outcome follows from
  these software checks.

Maintainer follow-up before operational use: obtain qualified inspection
records, a threshold basis, held-out future evidence and calibrated forecast
intervals. Test sensitivity to GP assumptions and the Monte Carlo time grid.
The GP prior drives long-range behavior; its 95th crossing quantile is
censored, not infinite life. No validated real likelihood mapping is supplied.
For heading data replacement, obtain stage-resolved directional limits and a
Tp/condition basis with provenance and rights; retain missing samples and the
illustrative caveat until review. Copy artifact paths and validation results
to the issues and documentation only after review; no automatic issue or wiki
posting is performed by the builders.
