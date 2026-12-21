# Fleet-wide brute-force riser run, December 2026

Revision 4, 20 December 2026. Two desk decisions were applied and the whole run was repeated ([#4868](https://github.com/vamseeachanta/digitalmodel/issues/4868), [#4866](https://github.com/vamseeachanta/digitalmodel/issues/4866)). The VIV screen has a long-riser path for risers longer than 100 diameters, and the drillship tensioner row is read as a system rating of all 16 units, an assumption.

Revision 3, 20 December 2026. The drilling-riser static response, operating envelope and drift-off screen now use the effective tension varying from the top tension to the lower flex-joint tension (top tension less the apparent weight of riser and contents), and flag angles above 10° ([#4860](https://github.com/vamseeachanta/digitalmodel/issues/4860)). The whole run was repeated.

Revision 2, 19 December 2026. The whole run was repeated after four corrections to the tools. Drillship tensioner passes are withdrawn, the moonpool check no longer uses vessel offset, the drift-off screen uses a lower wave-drift force, and the VIV screen states its S-N curve.

## Answer

The run covered {{cases}} cases and made {{runs}} tool runs in {{wall}} s. The closed-form tools do their arithmetic correctly: every closed-form comparator agrees within 0.1 %, and no run ended in an unexpected error ({{exceptions}} exceptions). The varying-tension flex-joint angle has no closed form; its comparator, the string formula with a first-order end layer, agrees within 0.1 % for {{static_compared_close}} of {{static_compared}} distinct inputs and differs by up to {{static_compared_max_pct}} % where the end layer is a large share of the angle (short risers at low bottom tension). On such a case a finite-element beam reproduces the tool to 1e-5 (`tests/drilling_riser/test_varying_tension_default.py`). The weak points are modelling choices and missing inputs:

- **Lower flex-joint angle now uses varying tension (revision 3).** Revision 2 used one constant mid-length tension. With tension varying along the riser, the lower angle is {{angle_ratio_bare_min}} to {{angle_ratio_bare_max}} times the revision 2 value on bare joints and {{angle_ratio_foam_min}} to {{angle_ratio_foam_max}} times on foamed joints (cases up to 10° at constant tension). Of the {{static_pass_constant}} cases that passed the 2° mean limit at constant tension, {{static_pass_lost}} now exceed it and {{static_pass_gained}} change the other way; {{static_pass}} pass. {{angle_over_10}} cases have a flex-joint angle above 10° and carry the small-angle flag.
- **{{drillship_fail}} drillship cases exceed the tensioner rating (revision 4).** The 3,600 kips of the drillship row is now read as the rating of the whole 16-unit system, 225 kips for each unit. That reading is an assumption, the lower of the two in the registry summaries, because the source page is not public. With one unit failed, {{drillship_pass}} drillship cases pass and {{drillship_fail}} exceed the rating; an independent count of top tension above 3,375 kips gives {{drillship_fail_total}}. Every case that exceeds it is a bare riser (no foam) at 2,377 m or deeper.
- **Moonpool clearance is not evaluated.** The check now needs the drop from the upper flex joint to the hull bottom, which the public rig table does not give. {{moonpool_cases}} cases have a moonpool size and {{moonpool_checked}} are checked. A pass of the operating envelope does not cover the moonpool.
- **Foam drag is missing from the operating envelope.** The tool puts current on the 21 in pipe, not the 49 in foam. Of {{foam_pass_tool}} foamed cases inside its angle limit, {{foam_pass_lost}} exceed it with drag on the foam.
- **The VIV screen now gives verdicts on long risers, but clears none (revision 4).** All {{viv_long}} of {{viv_ran}} runs are longer than 100 diameters and take the long-riser path. A mode counts when its power-in length is more than 10 % of the riser length, an assumed input. The unit modal stress is the pinned-beam value E (OD/2) D (nπ/L)². The damage of the dominant mode decides the verdict. {{viv_fail}} runs fail: the dominant mode uses more than the allowable damage. {{viv_t10}} escalate because it uses more than 10 % of the allowable, where the multi-mode response would matter. The other {{viv_t6}} would clear on cross-flow alone, but in-line lock-in is not assessed for risers, so they escalate (T6). {{viv_pass}} runs pass. The verdict is the same at power-in fractions of 5 % and 20 % in {{viv_sensitivity_same}} of {{viv_ran}} runs. In the benign class, {{viv_long_pass_benign}} of {{viv_benign}} runs clear on cross-flow alone.

For the fleet itself, required top tension grows linearly with depth, and foam matters more than any other input. A bare riser at 3,000 m needs 16 to 20 MN, against 4 to 7 MN with 90 % foam. Nearly all SCR and SLWR cases have a feasible static shape from 500 m to 3,000 m; the failures are in shallow water.

All values are static screening results for generic risers. They do not qualify any rig, host or riser.

## What ran

| Family | Cases | Built from |
|---|---|---|
| Marine drilling riser | {{drilling_cases}} | 222 rated rigs at standard depths within their rating and at the rating; 5 metocean classes; 2 mud densities; 2 foam levels; 2 current profiles. 257 unrated rigs give one stopped case each |
| SCR, lazy-wave SCR, flexible | {{production_cases}} | 33 floating hosts at their own depth and 4 generic host types at the 6 standard depths; 8 line choices; 5 metocean classes; 2 contents. 20 hosts without a depth give one stopped case each |
| Completion/workover riser | {{workover_cases}} | rated rigs at 500 m, 1,000 m and 2,000 m; 3 top tensions |

Table 1. Case matrix. Inputs and their status (cited or assumed) are in `data/riser_fleet_study/study.yml`.

Many rigs share a depth rating and type, so the {{cases}} cases reduce to {{unique}} distinct inputs. Each distinct input was evaluated once and joined back. Inside the riser configuration cases, {{grid}} grid shapes were solved. The run used {{workers}} worker processes and {{cpu}} minutes of processor time. Other jobs were active on the machine, so the run time is indicative.

Named FPSO and host tables are withheld from the public fleet repository. Floating hosts therefore come from the public sanctioned-projects table. Rigs and hosts are identified by number only; `source_row` in `rigs.csv` and `hosts.csv` points to the row of the public table at the commit named in `study.yml`.

The results use digitalmodel {{version}} with tool sources `{{sources}}`. That includes one fix made with this study: `structure.hydrodynamic_diameter_m` lets the VIV screen use the foam diameter for shedding and the pipe for stiffness. Before the fix, 26,740 foamed cases could not be represented.

## Results by tool

{{status_table}}

Table 2. Tool runs by outcome. Pass and fail refer to the criterion named in the `reason` column of the result table. Computed means that no criterion applies.

The large failure counts for static response and operating envelope come mostly from the chosen conditions. The 100-yr class uses a 4 % offset, which alone gives 2.3°, and the 10-yr, 100-yr and Brazil currents are applied to a connected riser. A drilling rig would disconnect or stop drilling before those conditions.

## Required top tension

![Required top tension against rated depth](figures/required-top-tension.png)

Figure 1. Top tension is 1.25 times the minimum slip-ring tension (ABS 2017 Eq. 3.2, with factors 1.05 and 0.96). All rigs use the same 21 in joint, so marks at one depth coincide.

{{tension_table}}

Table 3. Required top tension in MN at the standard depths. Mud density is in kg/m³.

## Flex-joint angle

![Flex-joint angle utilisation against depth](figures/flexjoint-angle.png)

Figure 2. Median over the two mud densities. A foamed riser needs less tension and catches more current, so its angle is larger.

![Effect of varying tension on the lower angle](figures/lower-angle-tension-variation.png)

Figure 3. Each mark is one distinct case with a constant-tension angle up to 10°. For the West Africa case of #4860 (2,500 m, bare joints, 1,200 kg/m³ mud) the tool now gives 7.05°, equal to the separate beam solution; the string formula gives 7.16° and the constant mid-length tension of revision 2 gave 3.42°. {{angle_over_10}} cases have a flex-joint angle above 10° (largest {{angle_max}}°); their results carry the small-angle flag and lie outside the linear model. At constant tension {{angle_over_10_constant}} lower angles exceeded 10° without a flag.

## Catenary risers

![SCR and lazy-wave utilisation by host](figures/scr-utilisation.png)

Figure 4. Best grid shape for each host, oil-filled 10 in pipe. The criterion is von Mises stress at 0.67 of yield (assumed). Axial stress from top tension governs in deep water, touchdown bending in shallow water. Below 2,500 m depth the selected SCR sits at the 20° edge of the angle grid.

![Touchdown bending stress against depth](figures/touchdown-bending.png)

Figure 5. Touchdown bending falls with depth, because the touchdown radius of the best shape grows. Beyond about 2,500 m the tension limit forces a steeper SCR and the stress rises slightly.

{{screen_table}}

Table 4. Riser configuration screen. Utilisation is stress over 0.67 of yield.

The flexible line passes its allowable tension and bend radius everywhere (largest utilisation {{flexible_max}}). It is one public example line type with no pressure, collapse or layer check, so this does not select a flexible pipe.

Touchdown fatigue ran on {{fatigue_ran}} cases and failed {{fatigue_fail}}, with a median usage of {{fatigue_median}}. The loading is an assumed quasi-static one, without dynamic touchdown motion, so fatigue life is not established. A dynamic stress history is needed.

## Completion/workover riser

{{workover_table}}

Table 5. Generic 8.625 in open-water riser. Tension ratio is top tension over weight in water. The rise time assumes that tension is held after release. The tensioner-rating result stops for the drillship class, as described above.

## Spot checks

{{spot_table}}

Table 6. Relative difference from an independent calculation: five spot cases per tool, and every distinct input. The comparator for modal and open-water periods is a string estimate that leaves out bending and end fixity, so a difference is expected. For `viv_screening` the value is the difference in the number of locked-in modes. The cases are listed in `data/riser_fleet_study/spot-checks.csv`. Drift-off, operability-atlas and lookup rows without a comparator are not included.

A zero difference shows that the code evaluates its formula correctly. It does not show that the formula suits the case; the angle finding comes from a tool with zero difference.

## Why cases could not run

{{stop_table}}

Table 7. The 15 most frequent reasons that a tool gave no verdict. Rules T6 and T10 belong to the VIV screen: in-line lock-in not assessed, and dominant-mode damage above 10 % of the allowable on the long-riser path. The full list is `data/riser_fleet_study/not-run-reasons.csv`.

## Ranked tool failures

Ranked by effect on a verdict, then by cases affected.

| Rank | Failure | Cases affected | Issue |
|---|---|---|---|
| 1 | Constant tension understated the lower flex-joint angle; no small-angle warning | corrected in revision 3; {{static_pass_lost}} of {{static_pass_constant}} constant-tension passes now fail; {{angle_over_10}} angles above 10° are flagged | [#4860](https://github.com/vamseeachanta/digitalmodel/issues/4860), corrected |
| 2 | Moonpool clearance has no input for the flex-joint height above the hull bottom | {{moonpool_cases}} cases with moonpool data, not evaluated | [#4862](https://github.com/vamseeachanta/digitalmodel/issues/4862), check corrected |
| 3 | Basis of the drillship tensioner row not confirmed | read as a system rating by desk decision (an assumption); {{drillship_fail}} drillship cases exceed it | [#4866](https://github.com/vamseeachanta/digitalmodel/issues/4866), assumed |
| 4 | Envelope has no foam diameter for drag | {{foam_pass_lost}} of {{foam_pass_tool}} foamed passes would change | [#4873](https://github.com/vamseeachanta/digitalmodel/issues/4873) |
| 5 | Wave-drift force was 8 times the full-reflection bound | corrected; {{drift_fail}} of {{drift_ran}} drift-off runs still fail | [#4864](https://github.com/vamseeachanta/digitalmodel/issues/4864) |
| 6 | VIV screen never reached a verdict on long risers | long-riser path added; {{viv_fail}} fail, {{viv_t10}} escalate on dominant-mode damage, {{viv_t6}} escalate only because in-line lock-in is not assessed | [#4868](https://github.com/vamseeachanta/digitalmodel/issues/4868), in-line open |
| 7 | Operability atlas holds two depths and a hidden tension | 38,080 cases outside it | [#4870](https://github.com/vamseeachanta/digitalmodel/issues/4870) |
| 8 | Input gaps: no fatigue loading, named-rig rows, rig drafts, catalogue rows, flexible pipe or spar and TLP motions | up to 53,480 per tool | [#4872](https://github.com/vamseeachanta/digitalmodel/issues/4872) |
| 9 | Rig table rows that contradict each other, and joint weights in water | at least 15 rigs; all bare joints | [worldenergydata #2298](https://github.com/vamseeachanta/worldenergydata/issues/2298) |
| 10 | Lazy-wave analyser in `subsea.catenary_riser` is quarantined | 1,710 cases; the configuration screen covers them | known, #1949 |

Table 8. Ranked failures. Numbers are counts of cases, not of distinct inputs.

## Further checks on the tools

- **Operability atlas.** Where its depth matches, its verdict differs from a direct envelope run in {{atlas_pass_envelope_fail}} cases that pass in the atlas only and {{atlas_fail_envelope_pass}} that pass in the direct run only. The difference is the atlas's fixed tension, {{atlas_tension_min}} to {{atlas_tension_max}} times the tension each case needs, and its pipe-only drag.
- **Drift-off.** The watch circle is zero in {{drift_zero_circle}} of {{drift_ran}} runs, because the current alone exceeds the angle limit. The wave-drift force is now the full-reflection bound, ρgHs²/16 per metre of beam.
- **Tensioners.** With 3,600 kips read as a system total, {{drillship_fail}} of {{drillship_cases}} drillship cases exceed capacity with one unit failed. The open-water rating of the completion/workover riser uses the same row and now passes on drillships too.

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
