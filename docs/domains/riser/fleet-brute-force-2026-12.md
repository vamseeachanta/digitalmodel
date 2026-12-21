# Fleet-wide brute-force riser run, December 2026

Revision 4, 20 December 2026. Two desk decisions were applied and the whole run was repeated ([#4868](https://github.com/vamseeachanta/digitalmodel/issues/4868), [#4866](https://github.com/vamseeachanta/digitalmodel/issues/4866)). The VIV screen has a long-riser path for risers longer than 100 diameters, and the drillship tensioner row is read as a system rating of all 16 units, an assumption.

Revision 3, 20 December 2026. The drilling-riser static response, operating envelope and drift-off screen now use the effective tension varying from the top tension to the lower flex-joint tension (top tension less the apparent weight of riser and contents), and flag angles above 10° ([#4860](https://github.com/vamseeachanta/digitalmodel/issues/4860)). The whole run was repeated.

Revision 2, 19 December 2026. The whole run was repeated after four corrections to the tools. Drillship tensioner passes are withdrawn, the moonpool check no longer uses vessel offset, the drift-off screen uses a lower wave-drift force, and the VIV screen states its S-N curve.

## Answer

The run covered 60,165 cases and made 624,407 tool runs in 780 s. The closed-form tools do their arithmetic correctly: every closed-form comparator agrees within 0.1 %, and no run ended in an unexpected error (0 exceptions). The varying-tension flex-joint angle has no closed form; its comparator, the string formula with a first-order end layer, agrees within 0.1 % for 14,061 of 29,280 distinct inputs and differs by up to 7.09 % where the end layer is a large share of the angle (short risers at low bottom tension). On such a case a finite-element beam reproduces the tool to 1e-5 (`tests/drilling_riser/test_varying_tension_default.py`). The weak points are modelling choices and missing inputs:

- **Lower flex-joint angle now uses varying tension (revision 3).** Revision 2 used one constant mid-length tension. With tension varying along the riser, the lower angle is 1.77 to 2.25 times the revision 2 value on bare joints and 1.29 to 1.75 times on foamed joints (cases up to 10° at constant tension). Of the 12,483 cases that passed the 2° mean limit at constant tension, 4,461 now exceed it and 0 change the other way; 8,022 pass. 28,591 cases have a flex-joint angle above 10° and carry the small-angle flag.
- **4,700 drillship cases exceed the tensioner rating (revision 4).** The 3,600 kips of the drillship row is now read as the rating of the whole 16-unit system, 225 kips for each unit. That reading is an assumption, the lower of the two in the registry summaries, because the source page is not public. With one unit failed, 23,940 drillship cases pass and 4,700 exceed the rating; an independent count of top tension above 3,375 kips gives 4,700. Every case that exceeds it is a bare riser (no foam) at 2,377 m or deeper.
- **Moonpool clearance is not evaluated.** The check now needs the drop from the upper flex joint to the hull bottom, which the public rig table does not give. 15,240 cases have a moonpool size and 0 are checked. A pass of the operating envelope does not cover the moonpool.
- **Foam drag is missing from the operating envelope.** The tool puts current on the 21 in pipe, not the 49 in foam. Of 5,348 foamed cases inside its angle limit, 2,674 exceed it with drag on the foam.
- **The VIV screen now gives verdicts on long risers, but clears none (revision 4).** All 58,040 of 58,040 runs are longer than 100 diameters and take the long-riser path. A mode counts when its power-in length is more than 10 % of the riser length, an assumed input. The unit modal stress is the pinned-beam value E (OD/2) D (nπ/L)². The damage of the dominant mode decides the verdict. 29,698 runs fail: the dominant mode uses more than the allowable damage. 3,815 escalate because it uses more than 10 % of the allowable, where the multi-mode response would matter. The other 24,527 would clear on cross-flow alone, but in-line lock-in is not assessed for risers, so they escalate (T6). 0 runs pass. The verdict is the same at power-in fractions of 5 % and 20 % in 58,040 of 58,040 runs. In the benign class, 11,590 of 11,608 runs clear on cross-flow alone.

For the fleet itself, required top tension grows linearly with depth, and foam matters more than any other input. A bare riser at 3,000 m needs 16 to 20 MN, against 4 to 7 MN with 90 % foam. Nearly all SCR and SLWR cases have a feasible static shape from 500 m to 3,000 m; the failures are in shallow water.

All values are static screening results for generic risers. They do not qualify any rig, host or riser.

## What ran

| Family | Cases | Built from |
|---|---|---|
| Marine drilling riser | 53,737 | 222 rated rigs at standard depths within their rating and at the rating; 5 metocean classes; 2 mud densities; 2 foam levels; 2 current profiles. 257 unrated rigs give one stopped case each |
| SCR, lazy-wave SCR, flexible | 4,580 | 33 floating hosts at their own depth and 4 generic host types at the 6 standard depths; 8 line choices; 5 metocean classes; 2 contents. 20 hosts without a depth give one stopped case each |
| Completion/workover riser | 1,848 | rated rigs at 500 m, 1,000 m and 2,000 m; 3 top tensions |

Table 1. Case matrix. Inputs and their status (cited or assumed) are in `data/riser_fleet_study/study.yml`.

Many rigs share a depth rating and type, so the 60,165 cases reduce to 33,462 distinct inputs. Each distinct input was evaluated once and joined back. Inside the riser configuration cases, 265,050 grid shapes were solved. The run used 4 worker processes and 51 minutes of processor time. Other jobs were active on the machine, so the run time is indicative.

Named FPSO and host tables are withheld from the public fleet repository. Floating hosts therefore come from the public sanctioned-projects table. Rigs and hosts are identified by number only; `source_row` in `rigs.csv` and `hosts.csv` points to the row of the public table at the commit named in `study.yml`.

The results use digitalmodel 2.1.0 with tool sources `3b7448fe7a97b363`. That includes one fix made with this study: `structure.hydrodynamic_diameter_m` lets the VIV screen use the foam diameter for shedding and the pipe for stiffness. Before the fix, 26,740 foamed cases could not be represented.

## Results by tool

| Tool | pass | fail | computed | escalate | missing input | out of range | not implemented | exception |
|---|---|---|---|---|---|---|---|---|
| `drilling_riser.stackup` | 53,480 | 0 | 0 | 0 | 257 | 0 | 0 | 0 |
| `drilling_riser.tensioner_capability` | 47,680 | 5,800 | 0 | 0 | 257 | 0 | 0 | 0 |
| `drilling_riser.static_response` | 8,022 | 45,458 | 0 | 0 | 257 | 0 | 0 | 0 |
| `drilling_riser.stroke` | 53,448 | 32 | 0 | 0 | 257 | 0 | 0 | 0 |
| `drilling_riser.operating_envelope` | 8,456 | 45,024 | 0 | 0 | 257 | 0 | 0 | 0 |
| `drilling_riser.operability_atlas` | 0 | 13,860 | 0 | 1,540 | 257 | 38,080 | 0 | 0 |
| `drilling_riser.drift_off` | 3,510 | 19,490 | 0 | 0 | 30,737 | 0 | 0 | 0 |
| `drilling_riser.modal_periods` | 0 | 0 | 53,480 | 0 | 257 | 0 | 0 | 0 |
| `drilling_riser.open_water_tension` | 1,848 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| `drilling_riser.open_water_rating` | 1,848 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| `drilling_riser.open_water_periods` | 0 | 0 | 1,848 | 0 | 0 | 0 | 0 | 0 |
| `drilling_riser.open_water_release` | 0 | 0 | 1,848 | 0 | 0 | 0 | 0 | 0 |
| `riser_configuration_screen` | 3,240 | 180 | 0 | 0 | 20 | 1,140 | 0 | 0 |
| `flexible_catenary_kernels` | 1,140 | 0 | 0 | 0 | 20 | 0 | 0 | 0 |
| `subsea.catenary_riser` | 0 | 0 | 1,710 | 0 | 20 | 1,140 | 1,710 | 0 |
| `viv_screening` | 0 | 29,698 | 0 | 28,342 | 277 | 0 | 0 | 0 |
| `riser_fatigue` | 2,278 | 2 | 0 | 0 | 56,037 | 0 | 0 | 0 |
| `riser_database.rig_lookup` | 0 | 0 | 0 | 0 | 53,737 | 0 | 0 | 0 |
| `riser_database.config_lookup` | 0 | 0 | 1,380 | 0 | 5,048 | 0 | 0 | 0 |

Table 2. Tool runs by outcome. Pass and fail refer to the criterion named in the `reason` column of the result table. Computed means that no criterion applies.

The large failure counts for static response and operating envelope come mostly from the chosen conditions. The 100-yr class uses a 4 % offset, which alone gives 2.3°, and the 10-yr, 100-yr and Brazil currents are applied to a connected riser. A drilling rig would disconnect or stop drilling before those conditions.

## Required top tension

![Required top tension against rated depth](figures/required-top-tension.png)

Figure 1. Top tension is 1.25 times the minimum slip-ring tension (ABS 2017 Eq. 3.2, with factors 1.05 and 0.96). All rigs use the same 21 in joint, so marks at one depth coincide.

| Water depth (m) | Rigs rated for it | Bare, 1,200 mud | Bare, 1,680 mud | Foam, 1,200 mud | Foam, 1,680 mud |
|---|---|---|---|---|---|
| 500 | 220 | 2.7 | 3.3 | 0.6 | 1.2 |
| 1,000 | 219 | 5.4 | 6.5 | 1.3 | 2.4 |
| 1,500 | 208 | 8.1 | 9.8 | 1.9 | 3.6 |
| 2,000 | 177 | 10.8 | 13.1 | 2.6 | 4.9 |
| 2,500 | 149 | 13.5 | 16.4 | 3.2 | 6.1 |
| 3,000 | 142 | 16.2 | 19.6 | 3.9 | 7.3 |

Table 3. Required top tension in MN at the standard depths. Mud density is in kg/m³.

## Flex-joint angle

![Flex-joint angle utilisation against depth](figures/flexjoint-angle.png)

Figure 2. Median over the two mud densities. A foamed riser needs less tension and catches more current, so its angle is larger.

![Effect of varying tension on the lower angle](figures/lower-angle-tension-variation.png)

Figure 3. Each mark is one distinct case with a constant-tension angle up to 10°. For the West Africa case of #4860 (2,500 m, bare joints, 1,200 kg/m³ mud) the tool now gives 7.05°, equal to the separate beam solution; the string formula gives 7.16° and the constant mid-length tension of revision 2 gave 3.42°. 28,591 cases have a flex-joint angle above 10° (largest 120.87°); their results carry the small-angle flag and lie outside the linear model. At constant tension 20,055 lower angles exceeded 10° without a flag.

## Catenary risers

![SCR and lazy-wave utilisation by host](figures/scr-utilisation.png)

Figure 4. Best grid shape for each host, oil-filled 10 in pipe. The criterion is von Mises stress at 0.67 of yield (assumed). Axial stress from top tension governs in deep water, touchdown bending in shallow water. Below 2,500 m depth the selected SCR sits at the 20° edge of the angle grid.

![Touchdown bending stress against depth](figures/touchdown-bending.png)

Figure 5. Touchdown bending falls with depth, because the touchdown radius of the best shape grows. Beyond about 2,500 m the tension limit forces a steeper SCR and the stress rises slightly.

| Type | Pipe | Cases | No feasible grid point | At depths (m) | Largest utilisation at 3,000 m |
|---|---|---|---|---|---|
| SCR | 8 in | 570 | 20 | 110, 150 | 0.91 |
| SCR | 10 in | 570 | 20 | 110, 150 | 0.93 |
| SCR | 12 in | 570 | 20 | 110, 150 | 0.93 |
| SLWR | 8 in | 570 | 20 | 110, 150 | 0.76 |
| SLWR | 10 in | 570 | 30 | 110, 150, 413 | 0.77 |
| SLWR | 12 in | 570 | 70 | 110, 150, 413, 500 | 0.77 |

Table 4. Riser configuration screen. Utilisation is stress over 0.67 of yield.

The flexible line passes its allowable tension and bend radius everywhere (largest utilisation 0.85). It is one public example line type with no pressure, collapse or layer check, so this does not select a flexible pipe.

Touchdown fatigue ran on 2,280 cases and failed 2, with a median usage of 2e-13. The loading is an assumed quasi-static one, without dynamic touchdown motion, so fatigue life is not established. A dynamic stress history is needed.

## Completion/workover riser

| Water depth (m) | Tension ratio | Top tension (kN) | Tension at EDP (kN) | First period (s) | Time to rise by the class stroke after release (s) |
|---|---|---|---|---|---|
| 500 | 1.1 | 1,703 | 792 | 11.3 | 2.5 |
| 500 | 1.3 | 2,012 | 1,102 | 10.1 | 2.1 |
| 500 | 1.5 | 2,322 | 1,411 | 9.2 | 1.8 |
| 1,000 | 1.1 | 2,092 | 828 | 20.9 | 2.9 |
| 1,000 | 1.3 | 2,472 | 1,208 | 18.5 | 2.4 |
| 1,000 | 1.5 | 2,852 | 1,588 | 16.8 | 2.1 |
| 2,000 | 1.1 | 2,870 | 898 | 37.0 | 3.6 |
| 2,000 | 1.3 | 3,392 | 1,420 | 32.4 | 2.8 |
| 2,000 | 1.5 | 3,914 | 1,942 | 29.2 | 2.4 |

Table 5. Generic 8.625 in open-water riser. Tension ratio is top tension over weight in water. The rise time assumes that tension is held after release. The tensioner-rating result stops for the drillship class, as described above.

## Spot checks

| Tool | Spot cases | Largest difference, spot cases | Unique inputs compared | Largest difference, all |
|---|---|---|---|---|
| `drilling_riser.stackup` | 5 | 0.0e+00 | 29,280 | 6.3e-16 |
| `drilling_riser.tensioner_capability` | 5 | 3.6e-07 | 29,280 | 3.6e-07 |
| `drilling_riser.static_response` | 5 | 3.4e-02 | 29,280 | 7.1e-02 |
| `drilling_riser.stroke` | 5 | 1.9e-16 | 29,280 | 2.2e-16 |
| `drilling_riser.operating_envelope` | 5 | 3.4e-02 | 29,280 | 7.1e-02 |
| `drilling_riser.drift_off` | 5 | 1.3e-16 | 1,992 | 3.5e-16 |
| `drilling_riser.modal_periods` | 5 | 6.6e-03 | 29,280 | 1.3e-02 |
| `drilling_riser.open_water_tension` | 5 | 7.5e-15 | 18 | 9.8e-15 |
| `drilling_riser.open_water_periods` | 5 | 2.3e-01 | 18 | 2.3e-01 |
| `drilling_riser.open_water_release` | 5 | 1.3e-14 | 18 | 1.3e-14 |
| `riser_configuration_screen` | 5 | 9.6e-14 | 3,120 | 1.9e-13 |
| `flexible_catenary_kernels` | 5 | 2.0e-14 | 1,040 | 1.9e-13 |
| `subsea.catenary_riser` | 5 | 3.3e-07 | 1,560 | 5.1e-07 |
| `viv_screening` | 5 | 1.6e+01 | 33,440 | 2.8e+01 |
| `riser_fatigue` | 5 | 7.7e-04 | 1,980 | 7.7e-04 |

Table 6. Relative difference from an independent calculation: five spot cases per tool, and every distinct input. The comparator for modal and open-water periods is a string estimate that leaves out bending and end fixity, so a difference is expected. For `viv_screening` the value is the difference in the number of locked-in modes. The cases are listed in `data/riser_fleet_study/spot-checks.csv`. Drift-off, operability-atlas and lookup rows without a comparator are not included.

A zero difference shows that the code evaluates its formula correctly. It does not show that the formula suits the case; the angle finding comes from a tool with zero difference.

## Why cases could not run

| Rank | Tool | Status | Reason | Cases |
|---|---|---|---|---|
| 1 | `riser_database.rig_lookup` | missing input | rig_riser_interface holds generic classes only; no row is joined to a named rig | 53,480 |
| 2 | `riser_fatigue` | missing input | no stress-range histogram: the drilling-riser tools are static | 53,480 |
| 3 | `drilling_riser.operability_atlas` | out of range | no atlas configuration at this water depth (atlas holds 1500 m and 2000 m) | 38,080 |
| 4 | `drilling_riser.drift_off` | missing input | rig table has no draft_m, displacement_t | 27,680 |
| 5 | `viv_screening` | escalate | rules T6 | 24,527 |
| 6 | `riser_database.config_lookup` | missing input | config_catalog has no reference row of this riser type within 10 % of the depth | 5,028 |
| 7 | `viv_screening` | escalate | rules T10 | 3,815 |
| 8 | `subsea.catenary_riser` | not implemented | LazyWaveAnalyzer.analyze() is quarantined | 1,710 |
| 9 | `drilling_riser.drift_off` | missing input | rig table has no draft_m | 1,400 |
| 10 | `riser_configuration_screen` | out of range | riser_type must be SCR or SLWR | 1,140 |
| 11 | `riser_fatigue` | missing input | no S-N data or layer stress factors for flexible pipe (data/flexible_pipe has no rows) | 1,140 |
| 12 | `subsea.catenary_riser` | out of range | Unknown material: flexible. Available: ['x65', 'api5l_x65', 'x70', 'api5l_x70'] | 1,140 |
| 13 | `drilling_riser.drift_off` | missing input | rig table has no displacement_t | 840 |
| 14 | `riser_fatigue` | missing input | no public motion RAO is held for host type tlp | 660 |
| 15 | `drilling_riser.drift_off` | missing input | rig table has no beam_m, draft_m, displacement_t | 560 |

Table 7. The 15 most frequent reasons that a tool gave no verdict. Rules T6 and T10 belong to the VIV screen: in-line lock-in not assessed, and dominant-mode damage above 10 % of the allowable on the long-riser path. The full list is `data/riser_fleet_study/not-run-reasons.csv`.

## Ranked tool failures

Ranked by effect on a verdict, then by cases affected.

| Rank | Failure | Cases affected | Issue |
|---|---|---|---|
| 1 | Constant tension understated the lower flex-joint angle; no small-angle warning | corrected in revision 3; 4,461 of 12,483 constant-tension passes now fail; 28,591 angles above 10° are flagged | [#4860](https://github.com/vamseeachanta/digitalmodel/issues/4860), corrected |
| 2 | Moonpool clearance has no input for the flex-joint height above the hull bottom | 15,240 cases with moonpool data, not evaluated | [#4862](https://github.com/vamseeachanta/digitalmodel/issues/4862), check corrected |
| 3 | Basis of the drillship tensioner row not confirmed | read as a system rating by desk decision (an assumption); 4,700 drillship cases exceed it | [#4866](https://github.com/vamseeachanta/digitalmodel/issues/4866), assumed |
| 4 | Envelope has no foam diameter for drag | 2,674 of 5,348 foamed passes would change | [#4873](https://github.com/vamseeachanta/digitalmodel/issues/4873) |
| 5 | Wave-drift force was 8 times the full-reflection bound | corrected; 19,490 of 23,000 drift-off runs still fail | [#4864](https://github.com/vamseeachanta/digitalmodel/issues/4864) |
| 6 | VIV screen never reached a verdict on long risers | long-riser path added; 29,698 fail, 3,815 escalate on dominant-mode damage, 24,527 escalate only because in-line lock-in is not assessed | [#4868](https://github.com/vamseeachanta/digitalmodel/issues/4868), in-line open |
| 7 | Operability atlas holds two depths and a hidden tension | 38,080 cases outside it | [#4870](https://github.com/vamseeachanta/digitalmodel/issues/4870) |
| 8 | Input gaps: no fatigue loading, named-rig rows, rig drafts, catalogue rows, flexible pipe or spar and TLP motions | up to 53,480 per tool | [#4872](https://github.com/vamseeachanta/digitalmodel/issues/4872) |
| 9 | Rig table rows that contradict each other, and joint weights in water | at least 15 rigs; all bare joints | [worldenergydata #2298](https://github.com/vamseeachanta/worldenergydata/issues/2298) |
| 10 | Lazy-wave analyser in `subsea.catenary_riser` is quarantined | 1,710 cases; the configuration screen covers them | known, #1949 |

Table 8. Ranked failures. Numbers are counts of cases, not of distinct inputs.

## Further checks on the tools

- **Operability atlas.** Where its depth matches, its verdict differs from a direct envelope run in 0 cases that pass in the atlas only and 1,363 that pass in the direct run only. The difference is the atlas's fixed tension, 0.50 to 2.12 times the tension each case needs, and its pipe-only drag.
- **Drift-off.** The watch circle is zero in 18,885 of 23,000 runs, because the current alone exceeds the angle limit. The wave-drift force is now the full-reflection bound, ρgHs²/16 per metre of beam.
- **Tensioners.** With 3,600 kips read as a system total, 4,700 of 28,640 drillship cases exceed capacity with one unit failed. The open-water rating of the completion/workover riser uses the same row and now passes on drillships too.

## Reproduce

```bash
uv sync --frozen --python 3.12 --extra test
uv run --frozen python scripts/riser_capability/fleet_brute_force/run.py --output data/riser_fleet_study
uv run --frozen python scripts/riser_capability/fleet_brute_force/report.py
uv run --frozen python scripts/riser_capability/fleet_brute_force/report.py --check
```

The case matrix is rebuilt from `rigs.csv`, `hosts.csv` and `study.yml`. To refresh the two host tables, run `matrix.py --refresh <worldenergydata checkout>`. The result table is `data/riser_fleet_study/results.parquet`, one row per case and tool, with the input hash, tool version and source hash in every row.

## Run-it-yourself prompt

> Run the fleet-wide riser study in `scripts/riser_capability/fleet_brute_force`. Change one assumed value in `data/riser_fleet_study/study.yml`, for example the rig offset of one metocean class, rerun `run.py` and `report.py`, and list which counts in Table 2 moved and why.
