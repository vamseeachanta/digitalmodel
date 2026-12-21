The stored `quantities` case already reports a 31.616% quantity-based capital
share, compared with 28.943% for `reference`. These are existing stored results,
not a new successful rerun. This change preserves the cost calculation and
adds an evidence register to its output.

Every numeric effective configuration input and calculated cost quantity has
either an exact-value public citation or the status `not established` with a
gap description. The register includes nested vessel rates, crew inputs,
substation coefficients, allowances and conversion factors. A citation is
invalidated if the input value changes. Existing aggregate bibliographies
remain available but do not automatically establish individual inputs.

The initial exact-value entry cites the full-time hours convention in
[BLS May 2023 OEWS, footnote (2)](https://www.bls.gov/oes/2023/may/oes499081.htm).
Other inputs remain explicitly not established in this register. The quantity
share measures the calculation method; it does not measure evidence quality
or establish suitability for a particular site.

With the repository dependencies available, run:

```sh
PYTHONPATH=src python examples/wind_energy/cost_share_evidence.py
python -m pytest tests/wind_energy -q -o addopts=''
```

The script reruns both cost bases and writes
`fixed_bottom_cost_share_evidence.json` beside itself. That summary omits
monetary values and includes the independent Lillgrund wake errors. The
crew test hand-checks one year as 25 people times 2,080 hours, then verifies
that cost divided by the configured unit rate gives 52,000 person-hours.
The headcount's applicability to this reference farm remains not established.

Validation on Python 3.12: 44 tests passed, two failed on missing dependencies,
and five modules failed collection. Missing Jinja2 and pylife prevent the
full workflow rerun and the new cost hand check. No dependencies were installed.
The summary artifact has therefore not been generated. A prepared environment
must complete the rerun and tests before this change is ready for merge.
