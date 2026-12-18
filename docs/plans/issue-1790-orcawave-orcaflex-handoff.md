# OrcaWave to OrcaFlex handoff proof (#1790)

The offline acceptance test is
`tests/hydrodynamics/diffraction/test_orcawave_handoff_semantics.py`.
It reads the public spreadsheets in `tests/fixtures/solver/` and checks native
OrcaFlex vessel hydrodynamics. It does not establish licensed load or run
compatibility, hull suitability or completeness of a simulation model.

## Existing coverage

PR #528 covers canonical inputs in `test_orcawave_semantic_roundtrip.py`.
The earlier handoff work (#1592, #1605) covers extraction, conversion and
file generation in `test_orcawave_to_orcaflex_pipeline.py` and
`test_orcawave_to_orcaflex_integration.py`. The latter now calls the production
bridge. The existing `vessel_type` YAML is a manifest referencing CSV files.
The proof reads the separate `native_vessel_type` YAML produced by the same
exporter. Pipeline-format sheets without unit or frame evidence retain the
legacy outputs and cannot establish native semantics.

Native workbooks outside the supported envelope are refused by `export_all()`
before any files are written, including the CSV, Excel and manifest outputs.
This includes rotated bodies, missing body positions and placeholder matrices.
The individual legacy export methods remain available for callers requiring
only those outputs. A regression test exercises all three refusal cases.

The native displacement reader supports the fixed sheet layout: DOF labels in
row 6, units in row 9 and 14 numeric columns from row 10 onward. Shifted headers
and trailing notes are unsupported.

## Test plan

Use the following surfaces under `src/digitalmodel/hydrodynamics/`. For each
step, compare to independent workbook cells and require the corresponding
corruption to fail.

| Surface | Evidence and acceptance |
| --- | --- |
| `hull_library/rao_extractor.py` and `hull_library/rao_database.py` | Store `L00_test01.xlsx` with `populate_database_from_xlsx`, save Parquet and reload by variation ID. Preserve raw amplitudes, phases and the `orcawave_source` metadata including filename, SHA-256, body, position, orientation, rotation unit and phase convention. Reject missing cells, invalid units and inconsistent DOF order or grids. |
| `diffraction/orcawave_to_orcaflex.py` and `diffraction/output_schemas.py` | Pair `xlsx_to_hydro_coefficients` from the same workbook with the restored RAOs via `rao_data_to_diffraction_results`. Compare all six motions at 50 frequencies and two headings. Convert rad/m to deg/m once. Check both triangles of every matrix and the separate infinite-frequency added mass. The bridge uses kg and N across linear, coupled and angular blocks. Require provenance to survive strict JSON. |
| `diffraction/orcaflex_exporter.py` | Parse `OrcaFlexExporter.export_all()` output. Check direction, signs, origins and every amplitude and phase in `VesselTypes[].Draughts[].DisplacementRAOs`. Read the frequency-dependent radiation tables in OrcaFlex SI (te and kN). Refuse unknown or placeholder matrices. |
| `convert_orcawave_xlsx_to_orcaflex` | Exercise the direct path with `L01_001_ship_raos.xlsx`. Convert periods with ω = 2π/T. Check the 22.5° response and both matrix families against reversed source rows. |

## Conventions and limits

[OrcaWave results tables](https://www.orcina.com/webhelp/OrcaWave/Content/html/Results%2CTables.htm)
define phase leads at the global origin. The proof retains the signed values
and declares leads in degrees relative to a crest. It assumes one aligned
body with X forward, Y port and Z up. The vessel and body origins coincide.
The [phase origin in vessel coordinates](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Importinghydrodynamicdata%2COrcaWave.htm)
is the negative body position. A translated test case distinguishes these origins.

For these zero-speed cases, [OrcaFlex requires symmetric radiation matrices](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Vesseltypes%2CStiffness%2Caddedmassanddamping.htm).
The exporter averages reciprocal entries only in the native tables and records
that policy in `General.Comments` with the workbook digest. The source and
bridge retain both entries. The infinite-frequency row carries added mass
alone. No damping measurement is inferred at that limit.
