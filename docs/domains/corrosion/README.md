# Corrosion allowance and remaining life (#5003, corrosion phase)

Code: `src/digitalmodel/corrosion_allowance/`. Tests: `tests/corrosion_allowance/`.
[Module report](../../reports/modules/corrosion_allowance/index.html): public API, worked example, design-life sweep and code-review findings.
This phase runs parallel to the current phase (`docs/domains/current/README.md`):
one reference case, each code's basis, the spread across codes, the step that
causes it, and a lookup table.

## Scope

Uniform wall loss on carbon / C-Mn steel pipelines, risers and structures.

- Allowance from a rate: `CA = r × (design life − coating credit)`.
- Pressure-design wall with allowance (ASME B31.4): `t_n = t + A`, `t = P_i D / (2 F E SMYS)`.
- Rate from two thickness readings (API 570): `r = (t_previous − t_actual) / Δt`.
- Remaining life (API 570): `RL = (t_actual − t_required) / r`; next thickness
  interval `min(RL/2, class maximum)`.
- Future corrosion allowance (API 579 Annex 2C, used in Part 4): `FCA = r × t_future`.

The API 570 arithmetic is not duplicated. `remaining_life.py` calls
`digitalmodel.asset_integrity.inspection_planning` (`corrosion_rate_mm_yr`,
`plan_inspection`). The register parser is shared with `current_loads.sources`.
Corroded-defect capacity (DNV-RP-F101 Part A/B, B31G) remains in
`digitalmodel.asset_integrity`; this module gives only the allowance and the
uniform-loss life.

## Code basis

Every value is in `src/digitalmodel/corrosion_allowance/data/corrosion_basis_register.yml`,
with its document, edition and clause. Entries marked `confirmed` were read by
the repository owner in the editions listed below during the review of PR #5037.
Newer editions were not read. Entries marked `to verify` have not been read
against the document, and they shall be read against the project edition before design use.

| Code (edition) | Rule | Value | Clause | Status |
|---|---|---|---|---|
| DNV-OS-F101 (2013) | internal C-Mn minimum, safety class Medium and High, liquid water | 3.000 mm | Sec. 6 D203 | confirmed |
| DNV-OS-F101 (2013) | C-Mn riser minimum, safety class Medium and High; no splash-zone rate | 3.000 mm | Sec. 6 D204 | confirmed |
| DNV-OS-F101 (2013) | no external allowance, submerged pipeline under CP | 0.000 mm | Sec. 6 D201 | confirmed |
| DNV-RP-F101 (2019) | defect growth projected at a constant rate | formula | Sec. 3 | to verify |
| DNV-RP-B401 (2021) | submerged structure under CP designed for the full life | 0 mm/yr | Sec. 1 to 3 | to verify |
| DNV-OS-J101 (2007) | splash-zone rate, North Sea; wind support structures | 0.3 to 0.5 mm/yr | Sec. 11 B200 | confirmed |
| NORSOK M-001 (2004) | maximum allowance, carbon-steel submarine pipelines (check on pipeline and riser rows) | 10.000 mm | 4.3.1 | confirmed |
| NORSOK M-001 (2004) | splash zone, structures: at least 5.000 mm with thin coating; above 17.5 years `(life − X) × 0.4 mm`, X = 5 yr thin, 10 yr thick | formula | 4.3.4 | confirmed |
| NORSOK M-001 (2004) | mooring chain: splash 0.4 mm/yr, submerged 0.1 mm/yr | rates | 5.9 | confirmed |
| API RP 1111 (2015) | burst limit on the wall less the allowance (as the burst route in `wall_thickness_codes/api_rp_1111.py`, #5152) | operator-specified | Sec. 4.3.1 | to verify |
| ASME B31.4 (2019) | `t_n = t + A`, A includes the allowance; `F = 0.72` | operator-specified | 403.2.1, 403.3.1 | to verify |
| ASME B31.8 (2020) | design formula `P = 2 S t F E T / D`; whether `t` excludes the allowance is to verify (the digitalmodel burst route deducts it, #5152) | operator-specified | 841.1.1, Ch. VI | to verify |
| API 570 (2016) | rate from two readings; remaining life; half-life interval, Class 2 maximum 10 yr | formula | 7.1.2, 7.2, 6.3.3, Table 1 | to verify |
| API 579-1 (2021) | FCA = rate × future time | formula | Annex 2C (2C.2.8, 2C.2.9), used in Part 4 | to verify |

Table: code basis held in the register.

Not held: a splash-zone rate for C-Mn risers (DNV-OS-F101 2013 gives only the
3.000 mm minimum), the NORSOK M-001 thick-coating minimum, the NORSOK M-001
carbon-steel minimum, and any free-corrosion rate for submerged pipe or
structures without CP. The mooring-chain rates (5.9) are held as given. Whether
they are diameter or surface losses is to be read in the clause.

## Reference case

12 in pipe, OD 323.9 mm, nominal wall 12.700 mm, 25-year design life. The pipe
rows are for a riser. Structure and mooring-chain rows show the splash and
submerged rules of the other services. Wall left is reported for the pipe rows only.

| Zone | Service | Code | Rule | Rate (mm/yr) | Allowance (mm) | Wall after allowance (mm) | Above NORSOK max | Clause status |
|---|---|---|---|---|---|---|---|---|
| splash | riser | DNV-OS-F101 | code minimum | - | 3.000 | 9.700 | no | confirmed |
| splash | structure | NORSOK M-001 (thin coating) | rate | 0.40 | 8.000 | - | - | confirmed |
| splash | structure | NORSOK M-001 (thick coating) | rate | 0.40 | 6.000 | - | - | confirmed |
| splash | structure | DNV-OS-J101 | rate | 0.30 | 7.500 | - | - | confirmed |
| splash | structure | DNV-OS-J101 | rate | 0.50 | 12.500 | - | - | confirmed |
| splash | mooring_chain | NORSOK M-001 | rate | 0.40 | 10.000 | - | - | confirmed |
| submerged_cp | riser | DNV-OS-F101 | code value | - | 0.000 | 12.700 | no | confirmed |
| submerged_cp | structure | DNV-RP-B401 | rate | 0.00 | 0.000 | - | - | to verify |
| submerged_free | mooring_chain | NORSOK M-001 | rate | 0.10 | 2.500 | - | - | confirmed |
| internal | riser | DNV-OS-F101 | code minimum | - | 3.000 | 9.700 | no | confirmed |
| internal | riser | API RP 1111 | not prescribed | - | - | - | - | to verify |
| internal | riser | ASME B31.4 | not prescribed | - | - | - | - | to verify |
| internal | riser | ASME B31.8 | not prescribed | - | - | - | - | to verify |

Table: reference-case spread, generated by `allowance.spread_table_markdown(allowance.reference_spread())`.

Hand checks (in `tests/corrosion_allowance/test_corrosion_allowance.py`):

- riser: splash minimum 3.000 mm, submerged under CP 0.000 mm, internal minimum 3.000 mm;
- structure splash, NORSOK M-001 4.3.4: `(25 − 5) × 0.4 = 8.000 mm` thin, `(25 − 10) × 0.4 = 6.000 mm` thick;
- structure splash, DNV-OS-J101: `0.3 × 25 = 7.500 mm` and `0.5 × 25 = 12.500 mm`;
- mooring chain: `0.4 × 25 = 10.000 mm` splash and `0.1 × 25 = 2.500 mm` submerged.

### Spread and its cause

| Step | Ratio |
|---|---|
| Splash, all rows with a value: 12.500 / 3.000 mm | 4.167 |
| Structure splash, NORSOK coating credit: thin / thick (8.000 / 6.000 mm) | 1.333 |
| Structure splash, DNV-OS-J101 range: 0.5 / 0.3 mm/yr | 1.667 |
| Riser internal: DNV-OS-F101 minimum against API RP 1111 / ASME B31.4 / B31.8 | 3.000 mm against operator-specified |

Table: spread by step for the reference case (`allowance.spread_summary`).

The splash zone carries the spread. For a riser, DNV-OS-F101 (2013) sets a
3.000 mm minimum and no rate. For a structure at 25 years, the rules give
6.000 to 12.500 mm, depending on the coating credit (NORSOK M-001) and on the
choice within the North Sea rate range (DNV-OS-J101). Submerged steel under CP
takes no external allowance. Internally, the spread is between a code that
prescribes a minimum (DNV-OS-F101) and codes that leave the number to the
operator (API RP 1111, ASME B31.4, ASME B31.8). It is not a spread between two numbers.

The riser's splash and internal minima are each 3.000 mm. Both fall below the
NORSOK M-001 10.000 mm submarine-pipeline maximum, and 9.700 mm of the 12.700 mm wall remains.

### Pressure wall and remaining life

The case uses illustrative inputs, not a worked job: X52 (SMYS 358.5 MPa),
`P_i = 15 MPa`, `F = 0.72`, `E = 1`.

- ASME B31.4 pressure wall: `t = 15 × 323.9 / (2 × 0.72 × 358.5) = 9.411 mm`.
  With `A = 3.000 mm`, `t_n = 12.411 mm`, below the 12.700 mm nominal wall.
- API 570: the reading at installation is 12.700 mm and the reading after
  8 years is 12.100 mm, so `r = 0.075 mm/yr`.
  `RL = (12.100 − 9.411) / 0.075 = 35.849 yr`. The next thickness interval is
  `min(17.925, 10) = 10 yr`, where the Class 2 maximum governs.
- API 579 FCA to that inspection: `0.075 × 10 = 0.750 mm`.

## Lookup table

`corrosion-allowance-lookup.csv` contains 126 rows and is regenerated by
`python -m digitalmodel.corrosion_allowance.lookup <out.csv>`. A test checks
that the committed file matches the generator.

- Rows: zone (`splash`, `submerged_cp`, `submerged_free`, `internal`) × service
  (`pipeline`, `riser`, `structure`, `mooring_chain`) × design life (10, 15,
  20, 25, 30, 40, 50 yr) × each code basis that applies. A (zone, service) pair
  with no rule held has no rows.
- Columns: `coating` (NORSOK splash rule), `rate_mm_per_yr`, `allowance_mm`
  (blank where the code prescribes no number or the value is not held),
  `governs` (rate / code minimum / code value / not prescribed / not held),
  `above_norsok_max` (pipeline and riser rows), `register_key`,
  `clause_status`, `basis`.
- Coating credit enters only through the NORSOK M-001 4.3.4 rule. For another
  credit, use `allowance_from_rate(rate, life, credit)`.

Limits of use:

- uniform wall loss at a constant rate; pitting, MIC, erosion and
  temperature-dependent rates are not covered;
- internal rates depend on the fluid (CO2, H2S, water cut, inhibition). Use
  `digitalmodel.cathodic_protection.corrosion_rate` (de Waard-Milliams,
  NORSOK M-506) for a rate, then `allowance_from_rate`;
- the riser splash-zone rate, the NORSOK M-001 thick-coating and carbon-steel
  minima, and free-corrosion rates for submerged pipe and structures are not held;
- the table checks the order of magnitude of a design allowance. It does not
  replace a corrosion assessment.

The issue's "checked against a worked job" criterion is not yet met. Only the
hand calculations in the tests check the table.
