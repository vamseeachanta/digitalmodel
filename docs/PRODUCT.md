# What digitalmodel is for

This file restates rules that other files already set. Each rule names its source.
Where sources disagree, the conflict is listed at the end. No rule here is new.

## Purpose

- digitalmodel is the Python engine for offshore, subsea and marine calculations.
  It feeds project reports, articles and the public MCP tools on aceengineer.com.
  Source: `AGENTS.md` lines 10-12; `.claude/product/mission.md`.
- The aim is finished engineering work that engineers use, trust and pay for.
  Source: `AGENTS.md` line 11.
- A calculation and its write-up come from the same case in one pass.
  Text, tables and figures use the same checked results.
  Source: `AGENTS.md` line 13; `.claude/product/mission.md`.

## Who it is for

- Engineers, and the agents working for them, who size, check and reassess systems.
  They can rerun a case and see what would change the decision.
  Source: `.claude/product/mission.md`.
- Three outputs: a project report, an article and a public MCP answer.
  Source: `.claude/product/mission.md`, "What the engineer gets".

## A good module

- It has a stable function signature. For an `mcp-candidate` issue the signature
  is pinned with a worked example in a test.
  Source: `AGENTS.md` line 27; `tests/contracts/test_mcp_candidate_functions.py`.
- It states the standard, edition and clause it implements.
  Source: `tests/contracts/mcp_candidate_functions.yaml`, field `standard`.
- It states the unit of each input and of the output.
  Source: `tests/contracts/mcp_candidate_functions.yaml`, field `units`.
- It refuses unusable input with a `ValueError` that names the input.
  Source: `tests/contracts/mcp_candidate_functions.yaml`, header and field `limits`.
- It pins one worked case against a reference value with a named source.
  Source: `tests/contracts/mcp_candidate_functions.yaml`, fields `expected` and `source`.
- A ported function stays in step with the website tool.
  Update the table and the website together.
  Source: `AGENTS.md` line 28; `tests/contracts/mcp_ported_functions.yaml`.
- It can be found in the module index, the operator map and the registry.
  Source: `AGENTS.md` line 34.

## A good result

- It leads with the decision.
  Source: `AGENTS.md` line 14.
- It gives the value, units, limit, margin, source edition and clause together.
  Source: `AGENTS.md` line 14; `.claude/rules/engineering-register.md` rule 2.
- A value without a source reads `not established`, and the gap is named.
  A decision that depends on it stays open.
  Source: `AGENTS.md` line 14; `docs/vision/CALCULATIONS-VISION.md`, "Give the answer".
- It records inputs, units, assumptions, method, revision and acceptance criterion.
  Source: `docs/vision/CALCULATIONS-VISION.md`, "Compare the cases".
- It says whether it is an initial screen or a design check.
  It keeps the required review and validation.
  Source: `docs/vision/CALCULATIONS-VISION.md`, "Give the answer".
- It shows how the answer changes with the project, the code, the regulator
  and the engineering inputs.
  Source: `AGENTS.md` line 13; `docs/vision/CALCULATIONS-VISION.md`.
- A failed or missing result never shows as a pass.
  A missing value reads "not evaluated".
  Source: `tests/contracts/test_report_writers_never_pass.py`.
- A screening result carries this notice word for word:
  "Screening result. Verify with a qualified engineer before use."
  Source, for example: `benchmarks/mcp_independent_check/check.py` line 21;
  `src/digitalmodel/code_checks/plan_appraisal_report.py` line 248;
  `src/digitalmodel/structural/structural_analysis/abs_buckling_workflow.py` line 17;
  `docs/lookup/sn_c203/README.md` line 173.

## How work is chosen

- The road map sets priorities. Each issue names the decision and deliverable it serves.
  Source: `AGENTS.md` line 17; `ROADMAP.md`.
- Take the highest-priority open `agent-ready` issue, oldest first.
  Source: `AGENTS.md` line 18.

## Conflicts and gaps

1. No source requires the notice "Screening result. Verify with a qualified
   engineer before use." for every screening result: `AGENTS.md`, the mission
   and the calculation guide do not. Several files use it word for word (for
   example those listed above), and several modules use near wording (for
   example `src/digitalmodel/subsea/catenary_riser/report.py` and
   `src/digitalmodel/power/datacenter/abs_fire_safety.py`). Some module tests
   check the notice in that module's own report, for example
   `tests/structural/structural_analysis/test_abs_w5_report.py` (exact wording)
   and `tests/subsea/catenary_riser/test_report_qualification.py` (near wording).
   No test or CI step checks that every screening result carries it.
2. The mission describes "senior-engineer opinion and deliverables" through the
   public MCP. The calculation guide separates an initial screen from a design
   check (`docs/vision/CALCULATIONS-VISION.md` line 34). No source says that every module is a screening tool.
   Which results must carry the notice is not established.
3. `AGENTS.md` asks for an edition and clause in every result. The citation
   schema that records them (`docs/standards/calc-output-citation.md`) is opt-in.
