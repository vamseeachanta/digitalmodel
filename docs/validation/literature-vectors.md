# Numerical test vectors for marine engineering

Use the [YAML cases](../../tests/fixtures/test_vectors/) to check a calculation
against a published value or a separate evaluation of a cited equation.
The December 2026 audit for #161 found 223 literature cases in 19 domains
against a target of 200. A further pile-capacity case comes from a public
dark-intelligence example.

Run the audit and the parameterized tests from the repository root.

```bash
python scripts/validation/audit_test_vector_coverage.py
python -m pytest tests/validation/test_vector_coverage_audit.py \
  tests/fixtures/test_vectors/test_literature_vectors_161.py \
  tests/naval_architecture/test_en400_{material_vectors,tensile}.py \
  $(git ls-files 'tests/*test_closed_form*161.py')
```

## Count cases

Read `numerical_targets` for the coverage decision. Each enabled literature
record needs a unique ID, a source, a section, table or page, inputs and
outputs with units, and a tolerance with a stated basis. A row with several
answers counts once. The older `literature_targets` count includes entries
with missing metadata. The audit checks declarations. Pytest compares
the stored answers with the calculations.

| Fixture directories | Cases per directory | Minimum |
| --- | --- | --- |
| cathodic_protection, hydrodynamics, structural | 10 | 10 |
| mooring_risers, viv_pipeline_subsea | 14 | 10 |
| asset_integrity, propeller | 8 | 5 |
| diffraction, drilling_riser, pipelines, production, subsea_risers | 6 | 5 |
| drilling, geotechnical, metocean_diffraction | 10 | 5 |
| fatigue | 24 | 5 |
| marine | 18 | 5 |
| naval_architecture | 36 | 5 |
| thermal | 11 | 5 |

Table 1. Enabled numerical literature cases by directory. The five named
high-priority domains use the ten-case threshold. The five-case threshold
applies to every other directory in the study. Drilling and drilling
risers, mooring and subsea risers, VIV and pipelines, and metocean and
diffraction each have separate checks.

## Reuse a case

Load `worked_examples` with `yaml.safe_load` and select `use_as_test: true`.
The [parameterized tests](../../tests/fixtures/test_vectors/test_literature_vectors_161.py)
show how to pass each input mapping to the appropriate function and check
every output. A per-output `absolute_tolerance` takes precedence over the
relative `tolerance`. The [shared input map](../../tests/fixtures/test_vectors/shared_parameters.yaml)
links symbols to domain-specific names and units. Each case supplies its
own values, including zero coefficients used to isolate load terms.

## Trace the evidence

The [document catalogue](../../tests/fixtures/test_vectors/document_intelligence/high-value-sources.yaml)
records the queries under `index_queries`. The audit tests look up five
domains by record ID in the [held-edition register](../../src/digitalmodel/citations/edition_evidence.yaml)
and two by document code and revision in the
[citation snapshots](../../tests/citations/fixtures/knowledge/wikis/).
The register records prior document comparisons. A wiki match establishes
the edition metadata only. The original catalogue estimates do not enter
the counts.

- The seawater fatigue cases combine the printed stress at ten million
  cycles with life calculated at a chosen 100 MPa range. The stress
  tolerance is half the last printed increment. The cycle tolerance
  covers numerical rounding of the tabulated curve.
- The new closed-form cases use synthetic inputs. Expected answers were
  evaluated separately from the engine. The diffraction check uses the
  Hankel recurrence at 45 decimal digits. The flexible riser cases check
  the small-angle approximation. Model error and field accuracy are
  outside these tolerances.
- The [pile example](../../tests/fixtures/test_vectors/geotechnical/pile_capacity.yaml)
  retains the five values and tolerances from the
  [public regression test](../../tests/geotechnical/test_pile_capacity_dark_intel.py).
  It is excluded from the literature total. The original private archive
  and its coverage beyond the public extracts are not established.
