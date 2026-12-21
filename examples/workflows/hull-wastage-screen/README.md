# Screen a hull thickness report

The [synthetic report](reference/hull-wastage.html) returns **SUBSTANTIAL
CORROSION MONITOR**. The deck has 0.4 mm remaining above renewal after
measurement uncertainty. The section and panel pass. See the
[hand calculations](../../../docs/domains/asset-integrity/hull-wastage-validation-2026-12-14.md)
and [numeric record](reference/hull-wastage.json).

## Run the example

Copy `input.yml` and `representative-elements.csv` together into a working
directory. From that directory run the following command in the project environment.

```sh
uv run python -m digitalmodel input.yml
```

The registered workflow is `hull-wastage-screen` with engine basename
`hull_wastage_screen`. It writes `results/hull-wastage.json` and
`results/hull-wastage.html`. Choose a fresh `output_dir` for each revision.
Relative paths resolve against the configuration directory. The CSV digest,
schema, units and row count are retained without the file path.

## Measurements

Use one reviewed representative reading per element. Supply either the local
UTF-8 `elements_csv` file or inline `elements` with the same fields. The two
families have distinct headers. Column order is free.

| Rule family | Required columns |
| --- | --- |
| `csr` | `id,as_built_mm,measured_mm,uncertainty_mm,corrosion_mm,voluntary_mm` |
| `percentage` | `id,as_built_mm,measured_mm,uncertainty_mm,renewal_mm` |

Use unique nonempty IDs, finite decimal millimetres and a dot decimal separator.
As-built and renewal thickness must be positive. All other readings and
additions must be nonnegative. Enter the uncertainty explicitly for each
element. The lower bound deducts this value and stops at zero. Diminution uses
the original measurement. Sampling, averaging, survey-zone selection and plan
interpretation are engineering inputs. The reader rejects extra or duplicate
columns, malformed records, URLs and network shares.

## Selected limits

Every supplied block needs its own `source` identifying the selected basis.
Set `limits.use_defaults: true` to fill omitted limits from the following
table. Otherwise provide the relevant values explicitly. Explicit values
take precedence. The report lists deviations from the three CSR references.

| Input | Default | Use |
| --- | ---: | --- |
| `limits.reserve_mm` | 0.5 | CSR monitor band above renewal |
| `limits.substantial_fraction` | 0.75 | Percentage family only, strict excess of allowable loss |
| `global.modulus_fraction` | 0.90 | Minimum current to gross modulus ratio at both extreme fibres |
| `global.na_corrosion_fraction` | 0.50 | Fraction of each neutral-zone corrosion addition deducted from gross for the target area |
| `pitting.pit_threshold_fraction` | 0.90 | Software detector setting relative to the representative measured background |
| `pitting.scattered_limit_fraction` | 0.20 | Exclusive upper limit for the scattered classification |

CSR uses as-built thickness less both the corrosion and voluntary additions.
Measurements below renewal require renewal review. Equality at renewal enters
the reserve band. Equality at the upper boundary passes. The percentage family
uses the approved renewal thickness directly. It supplies local findings only
because this workflow has no non-CSR global criterion.

## Strength and pitting

- Confirm `global.complete_section` and supply each contributing member's
  approved zone, orientation, span and centroid height in metres. Gross offered
  thickness in mm must equal as-built less voluntary addition. Deck, bottom and
  neutral-axis zones are required. Use the simple horizontal or vertical steel
  section idealization only. CSR global applicability requires a special
  survey confirmed by `special_survey: true` and `age_years` greater than ten.
- Supply `buckling` as one case or a list of cases. Enter longitudinal
  compression at reduced thickness in MPa, dimensions in mm, `gamma_m` and
  material properties as in the example. The plate width equals stiffener
  spacing. Omit `stiffener` for an unstiffened plate. A flat bar references
  a measured web. A tee also requires `flange_element_id` and `flange_width_mm`.
  The solver checks the plate field, column and tripping at full effective
  spacing with torsional restraint at frames. Use uniform longitudinal
  compression only. Shear, transverse compression and inelastic plate
  capacity remain unevaluated. A failed case requires strength and repair review.
- Supply `pitting.grids_mm` as one rectangular, equal-area grid per element
  for a reviewed survey patch on one face. Cells strictly below the detector
  threshold are counted by area. Four-connected cells form one pit. Zero
  pitted cells gives `NONE`. A nonzero fraction below the selected limit gives
  `SCATTERED`. At or above it the field needs survey review. Independently,
  the grid minimum less uncertainty is screened against the same local
  thickness limits even if no pits are detected. No local pit credit is taken.
  Rec. 84 provides container-ship survey context. Check the applicability of
  the UR Z10.4 double-hull tanker reference before selecting an intensity limit.

A known `RENEW` finding takes precedence. Missing or unsupported checks then
give `NOT_EVALUATED` and the shared action `ESCALATE`. Complete screens return
`SUBSTANTIAL CORROSION MONITOR` for a monitoring finding or `ACCEPT` when all
checks pass. These findings cover only the supplied section, grids and load
cases. Class survey review remains required.
