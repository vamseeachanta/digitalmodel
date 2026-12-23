# Public MCP: phased interaction, agentic JSON and optional report

**Answer.** Every public MCP calculation runs in five phases, and the caller is asked at two gates. The tool first reviews the input data and says what needs to be done. It then names the methods and the governing codes or regulators. Where two or more codes apply, it runs each of them. Where only one path exists, it names that path and goes on. The calculation returns one machine-readable JSON result. The tool then asks whether that JSON is to be handed to the caller's agent. Separately, it asks whether a human-readable report is wanted. The report is rendered only on a "yes", from the same JSON, with the calculation-report template. The tool never writes a report the caller did not ask for.

Status: proposal, 23 Dec 2026. The public server is the JavaScript port in `aceengineer-website/mcp-server`. digitalmodel supplies the calculations, the multi-code runner (`digitalmodel.code_sensitivity`) and the report template (`docs/domains/reporting/calculation-report-template.md`). The implementation split is in section 6.

## 1. The five phases

| Phase | What the tool does | What it returns | Moves on when |
|---|---|---|---|
| 1. Input review | Checks units, ranges, missing and conflicting inputs. Names any input that could change the decision | `input_review` block: accepted inputs with units, flags, missing items, assumptions offered | No blocking flag remains, or the caller accepts the offered assumptions |
| 2. Scope | States in one or two sentences what needs to be done for the question asked | `scope` block: the question, the quantity to compute and the decision it serves | Always (no gate) |
| 3. Methods and codes | Lists the methods held and the codes or regulators that govern. Two or more applicable codes: all run. One path: it is named and the tool proceeds | `basis` block: `path: "multi_code"` or `"single_path"`, each code with edition and clause, any code shown but not comparable with its reason | Always; a caller may restrict the codes |
| 4. Calculation | Runs every selected code from the same inputs | `results` block: value, unit, limit, margin and verdict per code; the governing code; the spread across codes | The calculation completes or refuses with a reason |
| 5. Output choice | Asks the caller which outputs to deliver | `next_actions` block with the two questions below | The caller answers |

Table 1. Phases. Phases 1 to 4 are one tool call when the input is complete; phase 1 returns early when it is not.

**The two questions in phase 5** shall be asked in this order:

1. "Hand the machine-readable result (JSON) to your agent?" (`handoff_json`)
2. "Do you also want a human-readable report?" (`report`)

The caller may answer both at once (`outputs: ["json", "report"]`). An agent caller that sets `outputs` in its first request skips the questions. A report is rendered only from the JSON of phase 4, by a second call that passes `result_id`. It does not rerun or change the calculation.

## 2. Rules

1. **No silent report.** `report` defaults to `false`. The server shall not render a report unless the request contains `outputs` with `"report"` or a follow-up call asks for one.
2. **One result, two views.** The JSON and the report shall carry the same `result_id`, input hash, values and verdicts. The report adds layout only.
3. **Single path is said, not hidden.** When one code or method applies, `basis.path` is `"single_path"`, and `basis.why_single` states why (for example "no other code in the registry covers a pipeline in the riser zone").
4. **Two codes are both run.** When two or more codes apply, each is run and reported with its value and verdict. The governing code is the one the caller chose, or the regulator's code for the stated jurisdiction. Otherwise it is the most onerous code, and the JSON says which rule picked it.
5. **Codes that answer another question are shown, not compared.** They appear with a reason and are left out of the spread (as `code_sensitivity` does now).
6. **Missing evidence is named.** A value without a source is `"not_established"`, with the missing item named.
7. **Asks are machine-readable.** Every question to the caller is an entry in `next_actions` with an `id`, the allowed answers and the default. An agent can answer without parsing prose.

## 3. JSON envelope

Every phase returns this envelope; later phases fill more blocks.

```json
{
  "schema": "aceengineer.mcp.result/1",
  "result_id": "r_7f3c2a",
  "tool": "pipe_burst",
  "phase": "output_choice",
  "input_hash": "sha256:…",
  "engine": {"package": "digitalmodel", "revision": "<commit>"},
  "input_review": {
    "accepted": {"od_mm": 323.9, "wt_mm": 15.9, "smys_mpa": 450, "design_pressure_mpa": 25.0, "zone": "pipeline"},
    "flags": [],
    "missing": [],
    "assumptions_offered": [{"id": "fabrication_factor", "value": 1.0, "why": "seamless pipe assumed; changes the DNV result by up to 7 %"}]
  },
  "scope": {"question": "Does the wall contain the design pressure?", "quantity": "burst utilisation", "decision": "wall thickness acceptance"},
  "basis": {
    "path": "multi_code",
    "codes": [
      {"code": "DNV-ST-F101", "edition": "2021", "clause": "5.4.2.2", "philosophy": "LRFD"},
      {"code": "API RP 1111", "edition": "2015", "clause": "4.3.1", "philosophy": "WSD"}
    ],
    "not_comparable": [{"code": "API RP 2RD", "reason": "riser code; the case is a pipeline"}],
    "governing_rule": "caller did not choose; most onerous code governs"
  },
  "results": {
    "per_code": [
      {"code": "DNV-ST-F101", "value": 0.82, "unit": "-", "limit": 1.0, "margin": 0.18, "verdict": "PASS"},
      {"code": "API RP 1111", "value": 0.74, "unit": "-", "limit": 1.0, "margin": 0.26, "verdict": "PASS"}
    ],
    "governing": "DNV-ST-F101",
    "spread": {"min": 0.74, "max": 0.82, "ratio": 1.108}
  },
  "warnings": [],
  "next_actions": [
    {"id": "handoff_json", "ask": "Hand the machine-readable result (JSON) to your agent?", "answers": ["yes", "no"], "default": "yes"},
    {"id": "report", "ask": "Do you also want a human-readable report?", "answers": ["yes", "no"], "default": "no", "format": ["html", "pdf"]}
  ]
}
```

The values above are layout placeholders, not a checked case.

Phase values: `input_review`, `scope`, `basis`, `calculated`, `output_choice`, `report_ready`, `refused`. A `refused` envelope carries `refusal: {reason, fix}` and no results.

**Report call.** `render_report({result_id, format})` returns `{result_id, phase: "report_ready", report: {format, url_or_inline, template: "calculation-report/1"}}`. The template is the one in `docs/domains/reporting/calculation-report-template.md`: page 1 answer, code spread and sign-off; page 2 capacities and methods; appendix with the working.

## 4. Use cases

Each use case is to become a fixture: the request, the expected envelope at each phase and the report trigger. The list covers both paths, the input-review return and refusals.

| # | Question | Tool / module | Path | What the case proves |
|---|---|---|---|---|
| U1 | Is this 12-inch pipeline wall enough for 25 MPa? | `pipe_burst`, `PRESSURE_CONTAINMENT` | Multi-code: DNV-ST-F101, API RP 1111, ASME B31.8, ISO 13623, PD 8010-2; riser codes shown not comparable | Spread, governing rule, not-comparable reasons |
| U2 | Same pipe, riser zone, no code chosen | `pipe_burst` | Multi-code with the pipeline-only codes excluded | Scope filter changes the code set |
| U3 | Will the pipe collapse at 1,500 m? | `pipe_collapse`, `COLLAPSE` | Multi-code | Second module on the same envelope |
| U4 | Fatigue life of a class F weld under this histogram | `sn_fatigue_life`, `SN_FATIGUE` | Multi-code (DNV-RP-C203 and others in the registry) | Histogram input review; thickness-effect assumption offered |
| U5 | Anode mass for a jacket, 25 years | `cathodic_protection_anode_design`, `CATHODIC_PROTECTION` | Multi-code with edition choice (B401 2010/2017/2021) | Edition is a choice the input review asks for |
| U6 | Lift a 40 t module: padeye check | `LIFTING_PADEYE` | Multi-code, FEA capacity row "not established" | Report shows a missing FEA row honestly |
| U7 | Weather window for a 12 h operation at Hs 1.5 m | `weather_window` | Single path (persistence analysis; no code) | `why_single` is stated; tool proceeds |
| U8 | Submerged weight of a coated pipe | `submerged_pipe_weight` | Single path | Single path in the same envelope |
| U9 | Burst check with wall thickness in inches and pressure missing | `pipe_burst` | Stops at phase 1 | Unit flag and missing input returned; no calculation |
| U10 | Burst check with internal pressure below external | `pipe_burst` | Refused | Refusal with a fix, no results |
| U11 | Agent asks with `outputs: ["json"]` | any | Either | Questions skipped; no report produced |
| U12 | Human answers "report: yes" after the JSON | any | Either | Second call renders from `result_id`; values identical to the JSON |
| U13 | Caller restricts to one code (`codes: ["API RP 1111"]`) | `pipe_burst` | Single path by caller's choice | `why_single` = "restricted by caller"; other codes listed as not run |
| U14 | Mooring line strength, chain, intact and damaged | `MOORING_STRENGTH` | Multi-code | Two limit states in one envelope |
| U15 | Corroded pipe remaining strength | `corrosion_capacity`, `CORRODED_PIPE_PRESSURE` | Multi-code (for example DNV-RP-F101 and B31G family as held) | Input review for defect geometry |

Table 2. Use cases. The code sets in column 4 are as the registry holds them on main; each fixture shall pin them from `code_sensitivity.registry` at its revision.

## 5. Acceptance checks

- Every use case in Table 2 has a fixture, and the server's response matches it at every phase.
- For U12, the report's values, verdicts and `input_hash` equal the JSON's.
- For U11, no report file or URL is created.
- No envelope with `report` unset carries a `report` block.
- `next_actions` validates against the schema for every phase that asks.

## 6. Implementation split

| Piece | Where | Notes |
|---|---|---|
| Envelope schema `aceengineer.mcp.result/1` (JSON Schema) | Website `mcp-server/`, with a copy pinned in digitalmodel `tests/contracts/` | Same pattern as `mcp_ported_functions.yaml`, so a change fails in both repositories |
| Phases 1 to 4 for multi-code tools | Website handlers, ported from `digitalmodel.code_sensitivity` (registry, scope reasons, spread) | Tools in Table 2 first |
| `render_report` | Calls the digitalmodel report template (`code_sensitivity.report.render_report`) or a JS port of it | Hosting choice is an owner decision: the website runs JS ports, not Python |
| Use-case fixtures | Website `tests/js/fixtures/`, expected values from the Python engine | As the parity suite does now |

Table 3. Where each piece lands.

## 8. Lookup mode, ad hoc calculation and the effort gate

A question goes to one of three tiers. The tier is decided in phase 1 and stated in the envelope (`tier`).

| Tier | When | What the caller sees | Cost to the caller |
|---|---|---|---|
| `lookup` | The answer is a row in a curated database | The database name, edition and row; the value; "based on database X, row Y". No calculation | One call |
| `short_calculation` | A closed-form or code calculation finishes in one call | The database rows used as inputs, then each step of the calculation with its clause and the result | One call |
| `long_analysis` | FE, CFD, dynamic or time-domain analysis is needed | The reason a short method is not enough, the analysis needed, the inputs still missing and a quoted cost. The tool stops there | Quoted, for example "about 5 calls"; nothing runs until the caller accepts |

Table 4. Tiers.

Rules for the tiers:

1. **Show the database.** Every lookup and every short calculation names the database, its edition or revision, and the row or table used. A value with no database row is `"not_established"`.
2. **Show the working.** A short calculation returns each step: formula, inputs with their database source, intermediate values and the result.
3. **Stop at the gate.** A `long_analysis` envelope has `phase: "quote"`, `quote: {analysis, why_needed, missing_inputs, estimated_calls}` and no results. It runs only on an explicit accept in `next_actions`. The caller is told plainly that the analysis spends their calls or tokens.
4. **Review before an ad hoc run.** An ad hoc analysis goes through phases 1 to 3 like any other request: inputs reviewed, databases shown, method and codes named. Then it runs.

Envelope additions: `tier`, `databases: [{name, edition, licence, rows}]`, `steps: [{formula, inputs, value, clause}]` for short calculations, and `quote` for long ones.

## 9. Topics, from current job demand

Topics are chosen from the skills that 2026 engineering postings ask for. A topic gets a lookup database first and short calculations second. FE and CFD are quoted as `long_analysis`.

| Topic | Seen in postings for | First lookup database | Short calculations | Long analysis (quoted) |
|---|---|---|---|---|
| Reliability and RAM | Reliability engineers: RBD, fault tree, Weibull, MTBF/MTTR, spares | Generic failure rates by equipment class. OREDA is licensed and cannot be redistributed; public sources (for example MIL-HDBK-217F, NSWC mechanical handbook) need a licence check first | MTBF, availability, Weibull fit, spares count | Monte Carlo RAM of a system |
| Maintenance strategy (RCM, FMECA) | Reliability and maintenance engineers; CMMS users | Failure modes and tasks by equipment class | Task interval from failure rate and cost | none |
| Risk-based inspection | Structural and integrity engineers (API RP 580/581 named) | Damage mechanisms and consequence classes | Probability and consequence screening, inspection interval | Full quantitative RBI |
| Pipeline and riser integrity | Pipeline integrity engineers (DNV-ST-F101, RP-F105, RP-F103, API RP 1111, ASME B31.8S named) | Pipe grades, SMYS/SMTS, wall tolerance, coating data | Burst, collapse, corroded-pipe strength, free-span screening (held now) | Global riser analysis, span FE |
| Fatigue | Analysis engineers (DNV-RP-C203) | S-N curves by class and environment (held now) | Miner damage, life | FE hot-spot stress |
| Cathodic protection | Integrity engineers (DNV-RP-B401, F103) | Current densities, anode capacities (held now) | Anode mass and count | CP potential field model |
| Marine operations and lifting | Analysis engineers (DNV-ST-N001, RP-N103 named) | Sling and shackle data, dynamic factors | Sling tension, padeye, weather window (held now) | Lift dynamics in OrcaFlex |
| Mooring | Analysis engineers | Chain and rope grades, MBL | Catenary, line strength (held now) | Coupled mooring dynamics |
| Data-centre mechanical and cooling | Data-centre mechanical and commissioning roles, up 65 % in a year in postings in the United States (Revelio Labs) | ASHRAE A and W classes, coolant properties, CDU and chiller data (AIC-04 records) | Coolant flow per kW, buffer-tank ride-through, heat rejection | Hall or cold-plate CFD |
| Asset integrity and FFS | Integrity engineers | Material and defect allowances | Remaining strength, remaining life | FE fitness-for-service |

Table 5. Topics. Source postings: [Airswift structural integrity](https://www.airswift.com/jobs/offshore-structural-integrity-engineer-topsides-1277382), [DOF analysis engineer](https://www.dof.com/vacancies/senior-analysis-engineer), [Rigzone pipeline integrity](https://www.rigzone.com/insights/job-descriptions-2/role-of-a-pipeline-integrity-engineer-in-offshore-inspections-365), [Rigzone reliability engineer](https://www.rigzone.com/insights/job-descriptions-2/what-are-the-tasks-of-a-reliability-engineer-in-oil-and-gas-319/), [Revelio Labs data-centre jobs](https://www.reveliolabs.com/blog/data-center-jobs-ai-skills-shortage). These are a small, search-based sample. They are indicative, not a market survey, and the pages were not read in full.

Use cases for the tiers, added to Table 2:

| # | Question | Tier | What the case proves |
|---|---|---|---|
| U16 | Failure rate of a centrifugal pump, generic | `lookup` | Database and row named; licence of the database stated |
| U17 | Availability of two pumps in parallel, given MTBF and MTTR | `short_calculation` | Database rows shown, then the steps |
| U18 | S-N curve for class D in seawater with CP | `lookup` | Row from the held S-N table |
| U19 | Hot-spot stress at a tubular joint with a non-standard brace | `long_analysis` | Quote returned; nothing runs |
| U20 | Caller accepts the U19 quote | `long_analysis` | Runs only after the accept |

## 7. Open decisions

- Whether `render_report` calls Python (a second deployment) or a JavaScript port of the template. The 21 Dec review (`docs/qa/2026-12-21-mcp-4735.md`) notes that a second deployment needs a separate hosting decision.
- The governing-code rule when the caller names a jurisdiction but no code: needs a jurisdiction-to-code table that does not yet exist.
- Report format: HTML only, or HTML and PDF.
- How a quote is priced (calls, tokens or money), and what counts as one call.
- Which reliability databases can be redistributed. OREDA cannot; each public handbook needs a licence check before any row is served.
