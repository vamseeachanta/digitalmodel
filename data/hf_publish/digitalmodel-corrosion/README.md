---
{
  "license": "cc-by-4.0",
  "configs": [
    {
      "config_name": "cathodic_protection",
      "data_files": [
        {
          "split": "train",
          "path": "cathodic_protection/train.jsonl"
        }
      ]
    },
    {
      "config_name": "galvanic_compatibility",
      "data_files": [
        {
          "split": "train",
          "path": "galvanic_compatibility/train.jsonl"
        }
      ]
    }
  ]
}
---

# digitalmodel-corrosion

Projection of committed explorer observations. No model is solved here.

## Provenance and limits

Engineering readiness: NOT_EVALUATED. Dataset export does not establish engineering qualification. Source and output digests are in manifest.json; source sidecars are retained under sources/. Text hashes and retained sources use LF newlines. The manifest records the build system and architecture; byte verification also compares this platform metadata.

### cathodic_protection

Synthetic structure/climate/coating sweep; rounded outputs.

Source: `docs/api/structural/cathodic-protection-explorer.json`; generator: `scripts/capabilities/build_cathodic_protection_explorer.py`.

Rows: 112. Columns: anode_count, anode_mass_kg, climate, coating, current_final_a, current_mean_a, design_life_years, structure.

### galvanic_compatibility

Ordered material-pair screening; source verdicts retained.

Source: `docs/api/corrosion/galvanic-compatibility-explorer.json`; generator: `scripts/corrosion/build_galvanic_explorer.py`.

Rows: 768. Columns: allowable_delta_v, anodic_member, delta_v, environment, environment_label, metal_a, metal_a_anodic_index_v, metal_a_label, metal_b, metal_b_anodic_index_v, metal_b_label, rank, verdict.

## Build

Built from digitalmodel commit `3a92785d523c8dab5ebc59400bec3539d86db2bd` on 2026-12-27 by `scripts/hf/republish_capability_datasets.py`.

| Table | Standard | Edition |
|---|---|---|
| cathodic_protection | DNV-RP-B401 | 2021 |
| galvanic_compatibility | MIL-F-14072 | D, Table VI (preliminary index heuristic). Only marine and industrial copper/passive stainless pairs use assumed flowing-seawater ranges (Dexter Table 1) |

Table: standards and editions declared by the source of each table.
