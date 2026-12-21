# Fixed-bottom wind farm cost evidence

The rerun reproduces the stored capital shares. The `quantities` case builds
31.616% of capital cost from quantities, 2.616 percentage points above the
29% criterion. The `reference` case gives 28.943%. The difference between
cases is 2.673 percentage points. No cost input or calculation changed.

The [summary](fixed_bottom_cost_share_evidence.json) gives both shares and
the evidence register for `quantities`. It cites 140 of 193 entries. The
remaining 53 are `not established`, including the loss assumptions, several
installation durations and the simulated vessel days. The share describes
the calculation method. Site applicability remains `not established`.

## Reading the register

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
