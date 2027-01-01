# Illustrative values against the computed static record

The prepared page retains computed static-line results only. Original response
values are removed rather than estimated. This table records what changes;
no original figure is promoted to an engineering result.

## Revision history

| Revision | Date | What changed and why |
| --- | --- | --- |
| R1 | 2026-10-14 | Static catenary lines and a traceable run record are added; unsupported illustrative response values are removed. |
| R2 | 2026-10-15 | The pinned source digest of the mooring design module is updated because merged change #2481 added a licence header and one module-docstring sentence. No numerical result changed. Python 3.11.14 replaces 3.11.15 as patch-version run metadata only. |
| R3 | 2026-10-18 | The citation-registry source pin is refreshed after a depth-band reference getter is added. The run-record link is made relative and the website export includes the linked record archive. Static solutions and acceptance criteria remain unchanged. |
| R4 | 2026-12-03 | The factor issuer is corrected to ABS. Quasi-static factors 2.00/1.43 replace dynamic factors 1.67/1.25 in the mooring_resilience static-equilibrium screen. This separate static-line record applies no standard factors; its source pins and citation prose are refreshed, and its outputs are regenerated. Static results and acceptance criteria remain unchanged. |
| R5 | 2026-12-04 | The source pins now include the spread and turret anchor radius correction and its regression tests. The five static line solutions use a separate force-based solver and retain the same geometry and tensions. |
| R6 | 2026-12-04 | The layout tests now require complete anchor counts, exact zero coordinates at equal line length and depth, and independently calculated spread radii. The test digest and dependent record are refreshed; the five static line solutions and acceptance criteria remain unchanged. |
| R7 | 2026-12-18 | The source pins are refreshed for merged changes #4356 and #4357. The citation registry gains a factor-description helper, and the simplified catenary module states the angle datum of its angle-based route. This record uses the unchanged force-based route; the five static line solutions and acceptance criteria remain unchanged. Python 3.12.13 replaces 3.11.17 as run metadata only. |
| R8 | 2026-12-19 | The source pins are refreshed for merged change #5076. The separate closed-form solver in mooring_design.py now refuses a line whose suspended length exceeds the line length, and its tests gain hand values. This record uses the unchanged force-based solver; the five static line solutions and acceptance criteria remain unchanged. |
| R9 | 2026-12-19 | The source pin of mooring_design.py is refreshed. Its line check now passes a utilisation equal to 1.0, through the shared limit comparison of #5315. This record uses the unchanged force-based solver; the five static line solutions and acceptance criteria remain unchanged. |
| R10 | 2026-12-20 | The source pins of citations/registry.py and orcaflex/mooring_design.py are refreshed for #4253: the ABS Position Mooring citation path moves to the engineering-standards wiki, and one registry constant now serves both modules. This record uses the unchanged force-based solver and applies no standard factor; the five static line solutions and acceptance criteria remain unchanged. |
| R11 | 2026-12-21 | The mooring_design.py docstring now cites DNV-ST-0359 (2025-12) for wind-farm cable scope. The source digest is updated. The five static line solutions and acceptance criteria are unchanged. |
| R12 | 2026-12-22 | The mooring_design.py material-model docstring now cites DNV-OS-E302 (October 2008, amended October 2009) Ch.2 Sec.2 Tables C1, C3 and E1 in place of Table B1, which is the reference list (#5703). The source digest is updated. The five static line solutions and acceptance criteria are unchanged. |
| R13 | 2026-12-23 | The source pin of citations/registry.py is refreshed for #6067: the anchor screening factor 1.5 is labelled a project assumption, with the DNV-OS-E301 July 2021 clause and factor unverified. This record applies no anchor factor; the five static line solutions and acceptance criteria are unchanged. Python 3.12.15 replaces 3.12.3 as run metadata only. |
| R14 | 2026-12-24 | The source pin of the simplified catenary module is refreshed for #6473: its solvers now refuse NaN, infinite, boolean and non-numeric input. This record passes only finite force, weight and depth values; the five static line solutions and acceptance criteria are unchanged. Python 3.12.16 replaces 3.12.15 as run metadata only. |
| R15 | 2026-12-27 | The source pin of the simplified catenary module is refreshed for #7846 (finding F2): solve_catenary_dict now refuses a q or X given with F that the force route does not reproduce within 0.0005 m. This record calls the force-based solver directly with no q or X; the five static line solutions and acceptance criteria are unchanged. Python 3.12.3 replaces 3.12.16 as run metadata only. |
| R16 | 2026-12-29 | The simplified catenary solver now checks both supplied angles against the force solution (#7846). The five static lines use force, weight and depth alone. Their results and criteria are unchanged. The run used Python 3.12.14. |
| R17 | 2026-12-30 | The simplified catenary wrappers retain the angle datum and identify missing inputs. The five static solutions are unchanged. The run used Python 3.12.15. |
| R18 | 2026-12-31 | The simplified catenary module checks its angle, weight and length inputs with the shared finite-value validator, and the forces wrapper refuses a missing weight, length or angle (#9166). The five static lines use the force route; their solutions and criteria are unchanged. The run used Python 3.12.16. |

| Source row or quantity | Original illustrative value | Computed replacement or removal | Reason |
| --- | --- | --- | --- |
| Matrix size | 120 cases | 120 recorded entries, 5 unique static solves, 60 entries with static lines, 60 not reproduced, 0 qualified environmental cases | Platform and sea-state labels do not establish independent response cases |
| Matrix axes | 3 platform classes, 4 concepts, 5 depths, 2 sea states | Labels retained in the native matrix; no independent environmental solves | Missing platform and numerical environmental inputs |
| Water depths | 200, 500, 1000, 1500, 2000 m | Computed static lines at these depths | Source-page depths are preserved |
| Spread angles | 120 or 90 degrees | Removed | No coupled spread geometry is solved |
| Offset-based pretension rule | Pretension selected to meet the offset band | Removed; prescribed force rule assumed for isolated statics | No environmental vessel equilibrium is solved |
| Three-line catenary cases | 30 | 30 entries referencing the five static lines | No coupled system or environmental response |
| Three-line catenary PASS / MARGIN / FAIL | 21 / 6 / 3 | Removed | Acceptance inputs and response criteria are absent |
| Three-line catenary original percentage column | 90.0% | Removed | No code-qualified cases |
| Three-line catenary dominant flag | Offset margin at deepest depth in survival | Removed | No vessel offset calculation |
| Four-line catenary cases | 30 | 30 entries referencing the same five static lines | Extra line count does not change an isolated line solve |
| Four-line catenary PASS / MARGIN / FAIL | 25 / 4 / 1 | Removed | Acceptance inputs and response criteria are absent |
| Four-line catenary original percentage column | 97.0% | Removed | No code-qualified cases |
| Four-line catenary dominant flag | Tension margin in survival | Removed | Prescribed statics are not environmental peak tension |
| Taut polyester cases | 30 | 30 entries marked not reproduced | No taut system calculation |
| Taut polyester PASS / MARGIN / FAIL | 18 / 8 / 4 | Removed | No taut system or frequency-domain response |
| Taut polyester original percentage column | 87.0% | Removed | No code-qualified cases |
| Taut polyester dominant flag | Surge period drift | Removed | No coupled natural-period or stiffness-sensitivity calculation |
| Chain-polyester hybrid cases | 30 | 30 entries marked not reproduced | No segmented hybrid model |
| Chain-polyester hybrid PASS / MARGIN / FAIL | 22 / 6 / 2 | Removed | No hybrid system or environmental response |
| Chain-polyester hybrid original percentage column | 93.0% | Removed | No code-qualified cases |
| Chain-polyester hybrid dominant flag | Anchor footprint at shallow depths | Removed | No hybrid geometry or anchor design |
| Three-line catenary stiffness | approximately 80 kN/m | Removed | Isolated force-based geometry does not calculate a restoring matrix |
| Four-line catenary stiffness | approximately 110 kN/m | Removed | No vessel restoring matrix |
| Hybrid stiffness | approximately 140 kN/m | Removed | No segmented model |
| Taut stiffness | approximately 220 kN/m | Removed | No taut restoring matrix |
| Offset band | 10.0% of depth | Removed | No qualified allowable or vessel equilibrium |
| Near-limit margin band | 10.0% | Removed | No acceptance classification |
| Stiffness sensitivity | plus or minus 20.0% | Removed | No stiffness sweep or concept ranking |
| Environmental return-period labels | operating one-year; survival hundred-year | Operating/survival labels only in record | Numerical environmental inputs are not stated or assigned |
| Delivery claims | 24-hour screening, 48-hour memo and project run | Removed | No delivery-time evidence |
| Static line resultant, horizontal force and geometry | Not given | Five native lines at the stated depths in results.json | Computed with assumed homogeneous wire and prescribed force rule |
| Empirical MBL/static-tension ratio | Not given | Computed per line; required standard factor not established | Held public example strength is not a certified component selection |

The removed quantities appear by name and reason under **Not reproduced** on the
prepared page; their original numerical values do not remain on that page.
The original page source is pinned by commit and digest in `basis.json`.
The prepared source is not published and its website tests remain open under
[the acceptance issue](https://github.com/vamseeachanta/workspace-hub/issues/2115).
