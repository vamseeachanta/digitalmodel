# Fixed-bottom wind farm cost evidence

The `components` case builds **77.909%** of capital cost from physical
quantities. That is 46.293 percentage points above `quantities` (31.616%)
and 48.966 points above `reference` (28.943%). All three runs use the same
600 MW farm, energy calculation and installation campaign. The two earlier
cost bases remain available unchanged.

The [summary](fixed_bottom_cost_share_evidence.json) ranks allowances by
their share of total capital cost in `quantities`. The three largest drive
the changes below. Each replacement enters hard cost once. The existing
soft cost fractions apply to the revised subtotal.

| Previous allowance | Previous share | Quantity used in `components` | Rate basis |
|---|---:|---|---|
| Turbine | 36.422% | 40,680 t of rotor-nacelle assemblies and 34,400 t of towers | Separate rates per tonne from a 12 MW benchmark |
| Substation topside design | 6.434% | 475,874.62 engineering hours | Professional services compensation per hour |
| Development and lease | 5.967% | 112.896 km² for the lease | Lease rate per km². Development remains an allowance. |

The higher turbine estimate largely offsets the lower design and lease
estimates. Total capital cost rises 0.026% from `quantities`. The share
measures the calculation method. Equivalent design scope, actual lease
boundaries and site-specific unit rates are **not established**.

## Quantity and rate sources

- **Turbine supply.** [IEA 15 MW, Table ES-1](https://docs.nlr.gov/docs/fy20osti/75698.pdf)
  gives 1,017 t and 860 t per machine. For each unit rate, split the
  [NREL 2024 review](https://docs.nlr.gov/docs/fy25osti/91775.pdf) turbine
  benchmark on slides 64–65 by component and divide by the corresponding
  [ORBIT 12 MW mass](https://github.com/NLRWindSystems/ORBIT/blob/ed8f76cb6c68901ca4f52bae8fb6e10b3b165cd3/library/turbines/12MW_generic.yaml).
  The rotor-nacelle proxy uses the nacelle plus three blades, 604 + 3 × 54
  = 766 t. ORBIT lists no separate hub mass. A match between these generic
  cargo masses and the turbine in the review is `not established`.
- **Topside design.** The [offshore project review](https://www.havtil.no/contentassets/0d56852bea5d41089a17321c2828e5d6/final---english-translation.pdf)
  reports 2,400,000 engineering hours for 14,835 t at DG4 after Figure 5-11.
  Apply this ratio to 2,941.5 t of substation topside. The
  [BLS December 2023 ECEC, Table 4](https://www.bls.gov/news.release/archives/ecec_03132024.htm)
  professional, scientific and technical services to construction ratio
  scales the existing hourly compensation. This covers labour only.
  Transfer from a production platform to a wind substation is `not established`.
- **Lease.** Allow half a grid spacing at each boundary, giving 40 cells
  of 1.68 km by 1.68 km. Multiply the review's slide 37 lease benchmark
  per kW by 4,000 kW/km² from [NREL's capacity density study, section 5](https://docs.nlr.gov/docs/fy24osti/86933.pdf).
  The rate uses that external density so changing turbine spacing changes
  lease cost at fixed capacity.

All four rates use the case year directly. The ORBIT procurement-year
factor applies only to the existing lines that require it.

## Reading the register

The register now cites 149 of 208 entries, up from 140 of 193.
The 59 entries marked `not established` include the four derived unit
rates, design hours and lease area. The original 53 gaps remain.

Each citation identifies a public table, equation or code location. Where a
value comes from arithmetic, the locator gives the conversion or calculation.
For example, the [BLS annual CPI-U series](https://www.bls.gov/cpi/tables/supplemental-files/historical-cpi-u-202412.pdf)
gives 304.702 / 313.689, rounded to 0.97135. The
[ORBIT example vessels](https://github.com/NLRWindSystems/ORBIT/tree/ed8f76cb6c68901ca4f52bae8fb6e10b3b165cd3/library/vessels)
supply operating limits. The [NREL review](https://docs.nlr.gov/docs/fy25osti/91775.pdf)
gives the fixed-bottom export length on slide 36 and the installation
breakdown on slides 37 and 65.

A changed value loses its citation. For monetary inputs the register checks
the SHA-256 digest of the parsed number's Python string representation.
This avoids duplicating rates. The summary omits both values and digests.

## Independent checks

The tower check divides cost by the turbine benchmark per kW to avoid
repeating a monetary value. The hand result is 40 × 860 t × 12,000 kW
× 0.15988700565 / 399 t = 165,416.93216 kW in those units. Halving tower
mass at fixed farm capacity halves the line.

For one full year, the port crew requires 25 people times 2,080 hours,
or 52,000 person-hours. The test divides crew cost by the configured hourly
rate and checks that result against 52,000. The headcount comes from
[BOEM Appendix II-A, Table 2.2-11](https://www.boem.gov/sites/default/files/documents/renewable-energy/state-activities/VNE%20COP%20App%20II-A%20Air%20March%202024_PUBLIC_0.pdf).
The full-time convention comes from
[BLS May 2023 OEWS, footnote (2)](https://www.bls.gov/oes/2023/may/oes499081.htm).

At Lillgrund, the root mean square errors in normalized downstream power
are 0.13175 for Gaussian and 0.09415 for Jensen over 48 measurements.
Both models keep the constants tuned at Horns Rev 1.

## Reproduce with the locked Python 3.12 environment

```sh
PYTHONPATH=src python examples/wind_energy/cost_share_evidence.py
PYTHONPATH=src python -m pytest tests/wind_energy -q
```
