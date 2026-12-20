# Capability datasets rebuilt from main (PRO-120, issue #5444)

The website capability page reads two tables from Hugging Face datasets that are older than main (aceengineer-website #434):

- `aceengineer/digitalmodel-atlas-explorer`, config `mooring_fatigue`;
- `aceengineer/digitalmodel-corrosion`, config `cathodic_protection`.

Both datasets are rebuilt from main into `data/hf_publish/`, with their other configs, because each upload replaces a whole dataset. The column names do not change. The rebuild was made at commit `e9870daa7a1aa736fe1e260521c315413059abf0` on 2026-12-20. The commit, date, standards and editions are in each `README.md` (section "Build") and in `build_record.json`.

The comparison below uses the website snapshots in `data/hf-cache/` of aceengineer-website at main on 2026-12-20. Each snapshot holds the first 100 rows of the published table and its total row count.

## Sources on main

| Config | Source on main | Standard (edition) |
|---|---|---|
| mooring_fatigue | `atlases/mooring_fatigue/944e46c340e7` (`refresh --check`: current) | DNVGL-OS-E301 (2018-07) |
| synthetic_rope_mooring_fatigue | `atlases/synthetic_rope_mooring_fatigue/f0479007181b` | DNV-OS-E301 (2018-07) |
| code_check | `atlases/code_check/b17bb4533347` | API-RP-2RD (2013) |
| cathodic_protection | `docs/api/structural/cathodic-protection-explorer.json` (regenerated on main: no change) | DNV-RP-B401 (2021, engine default) |
| galvanic_compatibility | `docs/api/corrosion/galvanic-compatibility-explorer.json` (regenerated on main: no change) | MIL-STD-889 (edition not stated by the generator) |

Table 1: sources of the rebuilt configs.

## mooring_fatigue

| Item | Published | Main |
|---|---|---|
| Rows | 312 | 156 |
| S-N curves | DNV-RP-C203 classes B1, B2, C, C1, C2, D, E, F | DNVGL-OS-E301 stud chain, studless chain, stranded rope, spiral rope |
| Stress and cycle grid | 13 stresses x 3 cycle counts | the same 13 x 3 |
| Damage, 11 MPa, 1e4 cycles | class D: 1.849e-6 | studless chain: 2.218e-4 |

Table 2: mooring_fatigue, published table against main.

The published table applied weld-detail curves to mooring chain. Main uses the DNVGL-OS-E301 chain and rope curves (digitalmodel #5105). No row has the same curve name in both tables, so the change cannot be counted row by row. On the 12 common grid points of the snapshot, studless-chain damage on main is 30 to 120 times the published class D damage, and 9.2 to 36.6 times the class F damage. The largest change is at the lowest stress, 11 MPa, where the ratio to class D is 120. The published table understated chain damage, on the unsafe side.

The `sn_curve` values change, so a page that selects a curve by name needs the new names; the column names are unchanged.

## cathodic_protection

| Column | Rows changed (of 100 compared) | New / published | Rows lower on main |
|---|---|---|---|
| anode_mass_kg | 100 | 1.0025 to 1.0201 | 0 |
| anode_count | 61 | 1.0000 to 1.0625 | 0 |
| current_mean_a | 100 | 1.0025 to 1.0201 | 0 |
| current_final_a | 100 | 1.0745 to 1.1166 | 0 |

Table 3: cathodic_protection, changes on the 100 rows of the snapshot (112 rows in both tables).

The largest change in anode count is 254 to 258 anodes (4-leg jacket, temperate, bare, 40 years). Its final current is 312.4 A published and 341.8 A on main. The largest relative change is 16 to 17 anodes (XL monopile, tropical, aged coating, 10 years). No value is lower on main, so the published table understated the anode count, on the unsafe side. The 12 rows outside the snapshot are not compared.

## Publishing

`python -m scripts.hf.republish_capability_datasets check` compares the folder with a rebuild from main and fails on any difference. `upload` runs the same check first, then uploads each folder in one commit and reads every file back. Upload is for the owner: it needs the Hugging Face token and publishes outward. After upload, `refresh-hf-data.js` in aceengineer-website refreshes the page snapshots. The scheduled workflow `capability-datasets-published.yml` runs `check` and `published` every night. Without network, `published` reports `skipped`.

The corrosion dataset licence is recorded as cc-by-4.0, the licence of the atlas dataset. The licence of the current corrosion dataset is not established, because the Hub cannot be reached from the build environment. The owner should confirm it before upload.
