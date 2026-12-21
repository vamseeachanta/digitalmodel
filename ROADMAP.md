# digitalmodel road map

The [mission](.claude/product/mission.md) sets the order of work. Start with
a decision an engineer needs to make. The same priorities apply to project
reports, articles and senior-engineer opinion and deliverables through the
public MCP.

## What comes first

1. **Correct an answer that could mislead an engineer.** Check the source,
   units and applicable limits. Add a test that catches the error. Update
   every affected report, article and MCP result together.
2. **Complete the analysis.** Add the missing check or comparison that could
   change the advice. Show how the result varies with the project, code,
   regulator and engineering inputs. Calculate and write in one pass.
3. **Reuse the checked case.** Turn a public example into an article or an
   MCP tool when it answers a recurring question. Check the tool against
   the Python result. Keep the same assumptions and limits visible.

Use this order to set issue priorities. Follow [AGENTS.md](AGENTS.md) to
pick from the queue. Judge project requests, module gaps and calculator ideas
by how they improve the answer. Build a solver, adapter or data table when
a named decision needs it.

## Decisions to work on

Name the deliverable and the question it answers. These examples show what evidence to include.

| Work | Question for the engineer | Evidence to deliver |
|---|---|---|
| [Pipeline wall](docs/domains/pipelines/roadmaps/wall-thickness.md) | Which limit sets the wall for this route? | Compare applicable code editions on the same pipe. Identify the regulator's requirement and show the effect of buckle arrestors. |
| [Connected drilling](docs/domains/risers/roadmaps/README.md) | When does the operating window close? | Hold mud weight and top tension fixed. Raise wave height and plot the first limit reached before widening the study. |
| [Cathodic protection](src/digitalmodel/cathodic_protection/README.md#edition-study) | Does a change of edition alter anode count? | Hold the pipeline fixed. Trace the change in current demand and mass to the cited inputs. |
| [Weather window](tests/contracts/mcp_ported_functions.yaml) | Is there enough time to complete the operation? | Vary the wave limit and required duration. Check that the public MCP tool reports the same usable windows as Python. |
| [OrcaFlex](src/digitalmodel/solvers/orcaflex/README.md) | Can a model support a design check? | Reproduce a jacket, pipeline or riser case from YAML. Test the workflow with a mock and verify the engineering result against a separate reference. |
| [Fitness for service](docs/domains/asset-integrity/ffs-readiness-review-2026-09-25.md) | Does the inspection support continued operation? | Compare the measured flaw with the applicable limit. Name any missing measurement or further assessment needed. |
| [Floating wind moorings](docs/domains/wind/roadmaps/floating-mooring-type-selector.md) | Which layouts fit the site? | Compare offset, footprint and anchor loads at each depth. State which soil and fatigue checks remain open. |
| [Offshore foundations](docs/domains/offshore-wind/foundations-roadmap.md) | Does the foundation carry the site loads? | Compare loads with capacity across soil profiles. Show which ground data could change the choice. |
| [Ship resistance](docs/domains/cfd/roadmaps/ship-resistance-cfd.md) | Can the prediction support a hull comparison? | Check the public benchmark against tank data and report grid uncertainty before applying the method to another hull. |

## When the work is ready

An engineer can reproduce the case, see which limit governs and tell when
the advice changes. Record any unsupported result as **not established**
and say what evidence is missing. Use the [calculation guide](docs/vision/CALCULATIONS-VISION.md)
for comparisons and the [module map](docs/maps/digitalmodel-operator-map.md)
to find the code and tests.
