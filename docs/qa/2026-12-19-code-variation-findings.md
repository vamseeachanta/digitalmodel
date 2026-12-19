# Code-variation studies: unsafe results found in digitalmodel, 19 December 2026

## Answer

On 19 December 2026, the "how codes vary" studies in llm-wiki ran digitalmodel functions against the codes they cite. Seven functions or curve sets gave results on the unsafe side of the code. The largest errors were in fatigue life: up to 16 times too long for mooring chain (#5101) and up to 31 times for one BS 7608 curve (#4265). One lifting lug passed at 0.92 where DNV 2.7-3 gives 2.83 (#5102). The three pipeline pressure checks allowed 1.09 to 1.37 times the code pressure (#5100, #5151). The tug towline check accepted a line one third too weak (#5121), and the dent screen understated strain by 27 % (#5058). Every finding has a fix pull request. Two fixes are on main: BS 7608 class D (#5104) and dent strain (#5129). The other six PRs were open at 12:00 UTC on 19 December. None of the seven defects reaches a public MCP tool: the 19 tools on aceengineer.com port other functions (Table 2). The fixes also change the process. Each fix adds a test that pins the code value. Each constant now names its source. Where no held source confirms a value, the function now refuses to run instead of returning a number.

## Findings

| # | Finding | Function | Error size | Consequence (what a user would have accepted) | Code clause | Fix PR | Merged? |
|---|---|---|---|---|---|---|---|
| 1 | Chain fatigue on a welded-detail curve | `mooring_fatigue` (DNV-RP-C203 class D, `seawater_cp`) | 3,476,000 cycles against 218,200 (E301): 15.9 times. Against API RP 2SK (144,300): 24 times | A studless chain with 1/16 of the claimed fatigue life | DNVGL-OS-E301 (July 2018) Ch.2 Sec.2 Table 4; API RP 2SK (2005) Table 3 | [#5105](https://github.com/vamseeachanta/digitalmodel/pull/5105) | No |
| 2 | Padeye check without the code's load factors | `lifting_lug` `lug_checks` | Utilisation 0.92 against 2.83 (DNV 2.7-3) and 1.14 (N001): the code value is 3.1 times the module's | A padeye that 2.7-3 fails at 2.83 and N001 fails at 1.14, reported as a pass | DNV 2.7-3 (2011) Appendix A, class R45; DNVGL-ST-N001 (2016) Appendix P.2, Table 16-5 | [#5107](https://github.com/vamseeachanta/digitalmodel/pull/5107) | No |
| 3a | BS 7608 class D held class B mean constants | `StandardSNCurves.BS_7608_REVISED_CURVES["D"]` | 27.5 times at 50 MPa, 15.5 times at 100 MPa. 30.8 times on the m = 3 line extended to 50 MPa | A class D weld with up to 1/31 of the claimed life | BS 7608:2014+A1:2015 16.2, Table 18 (C2 = 1.52e12, m = 3) | [#5104](https://github.com/vamseeachanta/digitalmodel/pull/5104) | Yes, 07:37 UTC |
| 3b | BS 7608 free corrosion took 2 off life, not 3 | `fatigue/sn_library.py` `BS7608:{B..G2}:free_corrosion` | 1.50 times (class D at 50 MPa: 6.07e6 against 4.04e6 cycles) | Free-corrosion lives 1.5 times too long | BS 7608:2014 16.3.4, Table 20 | [#5106](https://github.com/vamseeachanta/digitalmodel/pull/5106) | No |
| 3c | Legacy DNV presets and workflow CSV curve | `DNV_C_in_air`, `DNV_D_in_air`, `DNV_C_SEAWATER`; workflow CSV `m2 = 100000` | Branches missed the knee by 0.081 and 0.151 in log10 N. Several lives got longer with the fix; it is source-faithful, not more conservative | Curves that did not match the table they cited | DNV-RP-C203 (October 2011) Tables 2-1 and 2-2 | [#5039](https://github.com/vamseeachanta/digitalmodel/pull/5039) | Yes, 04:54 UTC |
| 4 | API RP 1111 combined load allowed full burst | `pipeline_pressure_workflow.api_combined_loading_check` | Pressure alone passed at 1.00 of burst; Eq. (8) stops at 0.90 (1.11 times the limit). Net external pressure was compared with burst, not collapse | A pipe at full burst pressure reported at utilisation 1.0. The cited clause, 4.3.4, does not exist | API RP 1111 (2009) 4.3.1.2, Eq. (8) | [#5113](https://github.com/vamseeachanta/digitalmodel/pull/5113) | No |
| 5 | DNV towline factor 2.0 | `tug.towline.towline_load` | Required MBL 60 t against 90 t for a 30 t tug: one third too low (73.2 t by the July 2020 rules) | A 60 t towline reported `adequate=True` on a 30 t tug | DNV ship rules (January 2010) Pt.5 Ch.7 Sec.2 D104, Table D1; DNVGL-RU-SHIP (July 2020) Pt.5 Ch.10 Sec.11 [3.6.3] | [#5123](https://github.com/vamseeachanta/digitalmodel/pull/5123) | No |
| 6 | Pressure containment omitted gamma_m and gamma_SC | `pipeline_pressure.dnv_pressure_containment_check` | Allowed 39.50 MPa against 36.12, 33.20 and 28.88 MPa: 1.09, 1.19 and 1.37 times for low, normal and high class | Incidental pressure up to 1.37 times the code limit in high safety class | DNV-OS-F101 (October 2013) Sec. 5 D201, Eq. 5.6; Tables 5-2 and 5-3 | [#5158](https://github.com/vamseeachanta/digitalmodel/pull/5158) | No |
| 7 | Dent combined strain used the stress form | `dent_assessment.dent_strain_b31_8` | 2.70 % against 3.72 % on the worked case: 27 % low | Dents cleared on the 6 % strain limit that exceed it; the `api579-dent-screen` example goes from 4.03 % ACCEPT to 6.78 % ESCALATE | ASME B31.8 (2018) Appendix R, as printed in PRCI PR-214-203806-R01 Eq. (4.1) to (4.4); the ASME text was not read | [#5129](https://github.com/vamseeachanta/digitalmodel/pull/5129) | Yes, 10:45 UTC |

Table 1. Findings. Error size is the module result over the code result, or the reverse where a lower module number is the unsafe one. Sources: each issue and its PR, as linked. The dent value 3.72 % was re-run on main at `ba97cb20`.

**Where each finding came from**

| # | Issue | Study that found it |
|---|---|---|
| 1 | [#5101](https://github.com/vamseeachanta/digitalmodel/issues/5101) | llm-wiki #1065, mooring line fatigue (open) |
| 2 | [#5102](https://github.com/vamseeachanta/digitalmodel/issues/5102) | llm-wiki #1068, padeye checks (merged) |
| 3 | [#4265](https://github.com/vamseeachanta/digitalmodel/issues/4265), 06:42 comment | llm-wiki #1066, fatigue S-N curves (open) |
| 4 | [#5100](https://github.com/vamseeachanta/digitalmodel/issues/5100) | Porting the Eq. (8) tool to the website (website issue 318) |
| 5 | [#5121](https://github.com/vamseeachanta/digitalmodel/issues/5121) | Porting the towline tool to the website (website issue 327) |
| 6 | [#5151](https://github.com/vamseeachanta/digitalmodel/issues/5151) | llm-wiki #1095, pipeline pressure containment (merged) |
| 7 | [#5058](https://github.com/vamseeachanta/digitalmodel/issues/5058) | Pinning the worked case for an MCP candidate (#5129) |

Table 1a. Origin of each finding.

**State of the open PRs at 12:00 UTC.** #5105, #5107, #5113 and #5123 have no failed check and wait for review. #5106 has one failed check. #5158 has a merge conflict and one failed check; its PR states that the failing test is corrected by #5113.

## Who could have been affected

**Public MCP tools: none.** The aceengineer.com MCP server (`mcp-server/tools` on main at `3ac6145`, 19 tools) ports none of the seven functions. Three tools sit close to a finding. Each one ports a different function, and that function matches the code.

| Public tool | Ports | Related finding | Why it is not affected |
|---|---|---|---|
| `sn-fatigue-life` | `fatigue.weld_fatigue_quickcheck` | 3 (S-N constants) | Uses DNV-RP-C203 (October 2011) Tables 2-1 to 2-3 only. No BS 7608 or API curve reaches it (#4265, 07:40 comment) |
| `pipe-burst` | `api_burst_pressure` | 4 (API RP 1111) | Returns the unfactored burst pressure and says so. It does not port the combined-load check |
| `sling-tension` | `rigging.statics.calculate_two_leg_sling_forces` | 2 (padeye) | Static sling forces only; states that no lifting standard is applied |

Table 2. Public tools beside the findings. Source: `portedFrom` in each tool file, website main `3ac6145`.

**Website tools in open PRs.** Three open website PRs touch the same topics. Each ports the correct function:

- PR 345, `pipe-pressure-containment-dnv`, ports `dnv_maop` with gamma_m and gamma_SC, not the faulty check of finding 6.
- PR 352, `pipe-combined-loading`, ports `api_combined_loading_internal_check` with M = 0, which is exact Eq. (8), and refuses net external pressure (#5113).
- PR 362, `towline-load`, ports `marine_operations.towing.check_towing_gear` (DNV-ST-N001 Table 11-18), which #5121 states is not affected.

**Direct users of the library.** Anyone who called the seven functions from Python, an atlas or an example before the fixes could have used these results. Atlases and examples affected:

- The mooring-fatigue atlas used class D for chain. #5105 rebuilds it on the four E301 curves, and a class D query now escalates.
- `mooring-fatigue@2` (experimental) used class D in free corrosion. #5105 moves it to the API RP 2SK curves.
- The lifting-lug atlas grid has no consequence factor. It applies a dynamic factor of 2.0 and a skew factor of 1.1 only. #5107 leaves the grid unchanged, and callers need to add the 1.30 to the load themselves.
- The `api579-dent-screen` example now escalates (#5129).

Dents cleared on the 6 % limit before #5129 merged should be screened again. The repository does not record outside users of the other functions, so their exposure is not established.

## What changed in the process

| Control | What it does | Where | On main? |
|---|---|---|---|
| Value-pinned guard tests | Each fix pins the code value from the study, so the old value fails the test. Examples: E301 and API chain lives, the four padeye rows, three containment pressures, towline at 30 to 120 t, dent cases checked against exact von Mises strain | Every fix PR in Table 1 | Yes for #5039, #5104 and #5129 |
| Cited constants | Every S-N catalogue record carries `source` (publication plus table or clause). A guard test fails on a record without one. One exception (HSE OTH 92/390) is pinned, and the guard lets the exception list only shrink | #5106 | No |
| Edition and clause in the result | Mooring fatigue, padeye and towline results name the standard, edition and clause they ran, and every load factor applied | #5105, #5107, #5123 | No |
| Refuse to run when the source is missing | `UnconfirmedSNCurveError` for BS 7608 S1 free corrosion and the API RP 2A X, X', E, K, K2 and ET curves. `ValueError` for: an LR towline factor; a welded-detail class on chain or wire without a stated override; an AISC padeye without a consequence factor; and `p_i < p_e` in the API RP 1111 checks | #5106, #5123, #5105, #5107, #5113 | No |
| Input validation | NaN, infinite, zero, negative or missing dent inputs raise a `ValueError` that names the field | #5129 | Yes |
| Withdrawn citations | Clauses that do not exist (API RP 1111 4.3.4) or do not hold the value (API RP 2SK on the CALM buoy curves, Table 5.5-1 on the chain factor of 5) are removed or corrected | #5113, #5105 | No |

Table 3. Process controls added by the fixes.

Most of these controls are in open PRs. Until those merge, main still returns the unsafe values for findings 1, 2, 3b, 4, 5 and 6.

## Next topics to check

| Topic | What is known | Reference |
|---|---|---|
| Wall thickness ignores corrosion allowance | RP 1111 and B31.8 burst checks allow 1.16 times the code pressure at 3 mm allowance | [#5152](https://github.com/vamseeachanta/digitalmodel/issues/5152), no PR |
| F101 single-defect default usage | Omits F1 = 0.9: 1.11 times the Part B pressure | [#5154](https://github.com/vamseeachanta/digitalmodel/issues/5154), PR [#5162](https://github.com/vamseeachanta/digitalmodel/pull/5162) open |
| VIV screening constants | F105 `gamma_on_CF` defaults to 1.3; the 2006 Table 2-2 gives 1.2 and the cited 2017 edition is not held. The C205 stability parameter is pi²/2 = 4.935 times low. The CF lock-in band is 4 to 8; C205 9.1.7 gives 3 to 16 for low mass ratios | llm-wiki #1067; no digitalmodel issue for these three points was found |
| Mooring design factor | `MooringDesigner` applies 1.67 at `dynamic_factor=1.0`; API RP 2SK needs 2.0 (module/code 0.84) | llm-wiki #1096 |
| CALM buoy fatigue curves | Chain K = 1.57e11 and wire K = 1.0e11 have no identified source; #5105 removes the API label but keeps the values | #5101 |
| Editions not read | API RP 1111 (2015), DNV-ST-F101 (2021), DNV ship rules after July 2020, DNV-RP-F101 (2015), DNV-RP-F105 (2017) | #5100, #5151, #5121, #5154, llm-wiki #1067 |
| Curves held only encrypted or not at all | API RP 2A (2014) Table 5.5-1; BS 7608 S1 free corrosion; ASME BTH-1; DNV-RP-C203 class T, BS 7608 TJ | #4265, #5102 |
| Weather window alpha factor | The public `weather-window` tool applies no forecast-uncertainty factor and says so; the Hs limit given must already include it | llm-wiki #1064 (open) |
| Studies not yet merged | Weather window (#1064), mooring fatigue (#1065), S-N curves (#1066), current loads (#1037), corrosion allowance (#1061), lift dynamic factors (#1089) | llm-wiki |

Table 4. Next topics, in order of known error size.

Each next topic should get the same treatment as the seven above. The study runs the function on one worked case beside the code. The fix pins the code value in a test. Where the source is not held, the function refuses to run.

## Sources

- digitalmodel issues #4265, #5058, #5100, #5101, #5102, #5121, #5151, and pull requests #5039, #5104, #5105, #5106, #5107, #5113, #5123, #5129, #5158, read 19 December 2026, 12:00 UTC.
- llm-wiki pull requests #1064 to #1068 and #1095 to #1097, `wikis/engineering-standards/wiki/concepts/*-and-code-variation.md`.
- aceengineer-website `mcp-server/tools` at `3ac6145`, and the heads of website PRs 345, 352 and 362.
- digitalmodel main at `ba97cb20`, for the dent re-run.
