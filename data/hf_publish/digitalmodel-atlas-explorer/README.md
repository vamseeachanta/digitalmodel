---
license: cc-by-4.0
pretty_name: digitalmodel Parametric Atlas Explorer
tags:
- engineering
- fatigue
- parametric
- synthetic
configs:
- config_name: mooring_fatigue
  data_files:
  - split: train
    path: mooring_fatigue/train.parquet
- config_name: synthetic_rope_mooring_fatigue
  data_files:
  - split: train
    path: synthetic_rope_mooring_fatigue/train.parquet
- config_name: code_check
  data_files:
  - split: train
    path: code_check/train.parquet
---

# Parametric Atlas Explorer

Synthetic screening outputs from the existing parametric atlases. Publication integrity checks do not establish engineering qualification.

Publication history is maintained in the repository's `docs/hf-atlas-publishing.md`.

## Data basis

schema_version: 1

The original grid and manifest bytes are preserved. Null or non-finite responses are rejected. No columns are withheld. Field units are encoded in axis names where available; cycles and damage are dimensionless. Unqualified field units require the source workflow documentation.

## mooring_fatigue

Rows: 156; response: `damage`.
Columns: stress_MPa, n_cycles, sn_curve, damage.
Standards declared by source: DNVGL-OS-E301 (2018-07).
Interpolation validation: PASS; max_rel_error = 2.171128437066586e-15 (threshold 0.1) (a surrogate check, not independent physical validation).

- Source SHA-256 `mooring_fatigue/grid.parquet`: `c05bab1a52cd591ac2aad48cc9b919278e7016560caf576df78fdf7d03e0b688`
- Source SHA-256 `mooring_fatigue/manifest.yaml`: `4127db4b4a1cac894e9f05a20bf2c27c110a0136683e03f07bb675989e07704f`

Citation sidecars: NOT_EVALUATED — source manifest supplies edition-only provenance; complete Citation sidecars and clause-level qualification remain required.

## synthetic_rope_mooring_fatigue

Rows: 120; response: `damage`.
Columns: tension_range_kN, n_cycles, MBL_kN, damage.
Standards declared by source: DNV-OS-E301 (2018-07).
Interpolation validation: PASS; max_rel_error = 8.353104168761017e-15 (threshold 0.1) (a surrogate check, not independent physical validation).

- Source SHA-256 `synthetic_rope_mooring_fatigue/grid.parquet`: `a0f48a65f415629a023abbe8080a2dd9fa03e52adbeaff112267c926c129d4e9`
- Source SHA-256 `synthetic_rope_mooring_fatigue/manifest.yaml`: `fdcfd0dcd115b73af8fd372040a22258b94689094ca20fcaea7cb16bb65fbe21`

Citation sidecars: NOT_EVALUATED — source manifest supplies edition-only provenance; complete Citation sidecars and clause-level qualification remain required.

## code_check

Rows: 2700; response: `utilisation`.
Columns: outer_diameter, wall_thickness, effective_tension_kN, bending_moment_kNm, smys, utilisation.
Standards declared by source: API-STD-2RD (2013-09).
Interpolation validation: PASS; max_rel_error = 0.06073249884098285 (threshold 0.1) (a surrogate check, not independent physical validation).

- Source SHA-256 `code_check/grid.parquet`: `0d585026a0c9a8987e00945f6aaacea0aadc69f6d572a6b4d3e97402ccafb4c5`
- Source SHA-256 `code_check/manifest.yaml`: `13ec8ce2c9ac4a0cac8f3ab675159fd581222aa4ce5330c0cb61c1909d5d6b93`

Citation sidecars: NOT_EVALUATED — source manifest supplies edition-only provenance; complete Citation sidecars and clause-level qualification remain required.

## Build

Built from digitalmodel commit `654e9d846a4aa1ba678db1719caa08f506ad386f` on 2026-12-27 by `scripts/hf/republish_capability_datasets.py`.

| Table | Standard | Edition |
|---|---|---|
| mooring_fatigue | DNVGL-OS-E301 | 2018-07 |
| synthetic_rope_mooring_fatigue | DNV-OS-E301 | 2018-07 |
| code_check | API-STD-2RD | 2013-09 |

Table: standards and editions declared by the source of each table.
