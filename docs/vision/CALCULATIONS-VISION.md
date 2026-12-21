# From calculation to engineering decision

digitalmodel is the Python engine for project reports, articles and public MCP tools.
The [mission](../../.claude/product/mission.md) defines the work. The [road map](../../ROADMAP.md) sets priorities.

## Compare the cases

Start with the decision and a reference case. Record the input sources, units,
assumptions, method, revision and acceptance criterion. State what stays fixed.

| What varies | What to show |
|---|---|
| Project | Compare the site, layout or operating duty with the reference case. Identify the load case that governs each design. |
| Code | Run the same case under each applicable code or edition. Cite the clause and explain which check or factor changes the margin. |
| Regulator | Cite the rule for the jurisdiction. Distinguish the required basis from alternatives. Show whether it changes the check, limit or action. |
| Engineering inputs | Vary the loads, dimensions or environment over a justified range. Show where the decision changes or report that it holds across the range. |

For example, the [anode study](../../src/digitalmodel/cathodic_protection/README.md#edition-study)
holds the pipeline fixed. Under the 2019 edition, higher current demand raises
the required mass from the 2010 case. The count rises from 9 to 34 anodes.
Check which edition the project and regulator require before using either count.

## Give the answer

Write the opinion and produce the figures from the same calculation in one pass.
Lead with the action and its limits. Put the governing value, unit, criterion
and margin together. Explain why the recommendation changes or stays the same.
When a value lacks a source, write **not established** and name the missing
evidence. Leave any decision that depends on it open.

- Cite the method and applicable clauses in code and the manifest. Keep the
  inputs, command and test so another engineer can repeat the comparison.
- Record the independent check, its tolerance and any gaps. Distinguish an
  initial screen from a design check. Keep required review and validation.
- In a report, identify the project, date, author and revision. Include the
  design basis, calculation sheets, results against each limit, code checks
  and outstanding work. See the [report engine](../domains/reporting/standard-report-engine.md)
  and [pipeline assessment](../reports/pipeline-ffs-assessment.html).
- For an article, publish a case the reader can rerun. For public MCP tools,
  check the [ported functions](../../tests/contracts/mcp_ported_functions.yaml)
  against Python. Include the assumptions and limits with the advice.

Apply the [analysis criteria](../standards/analysis-parametric-lookup-criteria.html)
and [workflow](../standards/engineering-analysis-workflow.html) to new and revised analyses.
They cover independent review, case coverage and revision control for lookup tables and atlases.

## Historical evidence

The [WRK-1179 record](https://github.com/vamseeachanta/digitalmodel/blob/d28bf0239fae441a7765cf08872ff8d55380aed7/docs/vision/CALCULATIONS-VISION.md#sprint-impact-wrk-1179)
reports that 42 of 455 standards moved from gap to done in the capability map.
These counts describe that review. Use the [operator map](../maps/digitalmodel-operator-map.md)
to find current code and tests.
