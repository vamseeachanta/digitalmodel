# Mooring static-line analysis — R18

Five homogeneous static line solutions are computed at the source page's depths.
Sixty catenary matrix entries reuse those solutions; sixty taut or hybrid entries
are not reproduced. No environmental case is qualified. The resultant is
constrained by prescribed, assumed pretension and is not peak sea-state tension.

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

The human-readable result is [report.html](report.html). Native line components,
geometry and every matrix entry are retained in [results.json](results.json).
The [manifest](manifest.json) binds output bytes, computation-module source
bytes and record inputs. [basis.json](basis.json) records provenance, units,
missing inputs and assumptions. [criteria.json](criteria.json) contains the
mathematical checks; required code factors remain unknown. [execution.json](execution.json)
records the criterion digest and UTC time before the first engineering run.
The time order is retained because the implementation is published as one commit.

The source matrix contains generic platform classes, catenary line counts,
water depths and operating/survival labels. Numerical environmental loads,
platform properties, fairlead geometry and certified line make-up are absent.
A homogeneous generic wire from the held MoorPy examples is assumed for the
catenary lines. Diameter selection, gravity, line-length ratio, surface fairlead,
frictionless seabed and the normalized pretension rule are explicit assumptions,
with repository locators in the basis. Platform and sea-state labels do not
change the single-line solution; they are not independent computations.

Provided empirical MBL/static-tension ratios are recorded. Required safety
factors and standards acceptance are not established. ABS, Guide for Position
Mooring Systems, April 2022, Section 3/7.7, Table 3 is the repository registry
locator for DEC mooring line factors. API RP 2SK, Design and Analysis of Stationkeeping Systems
for Floating Structures, Section 5 is a repository module locator; the governing
edition and clause title are not established. No licensed table values or
standards-derived numerical factors are applied or reproduced.

Tension checks require environmental demand and certified component strength;
offset checks require vessel equilibrium and allowable excursion; fatigue
requires qualified dynamic tension and component fatigue data. These remain
not established, together with stiffness, natural periods, damaged response,
taut/hybrid systems and anchor capacity. The mathematical checks establish
positive horizontal force, sufficient assumed line length and force closure
only. The assumptions do not establish station-keeping acceptance.

## Reproduction

From the repository root, with the repository environment available:

```sh
PYTHONPATH=src uv run --no-sources python docs/domains/mooring/screening/run_screening.py --receipt docs/domains/mooring/screening/execution.json --output-dir <output>
PYTHONPATH=src uv run --no-sources python docs/domains/mooring/screening/build_report.py --output-dir <output>
PYTHONPATH=src uv run --no-sources python -m pytest tests/docs/test_mooring_screening_run_record.py -q -p no:cacheprovider --basetemp <scratch>
```

The source/module digests and the loaded solver origin must match the pinned basis. The run rejects a changed
criterion digest or a criterion time at or after the first run. The native JSON
is read back and rerun for exact equality; report and manifest builds are compared
byte for byte. Numerical result text is bound to the record; additional numerical
claims are rejected, with only retained citation and revision metadata permitted.
Absolute output locations are execution inputs and are not saved
in the payload. Scratch output is retained separately from the source tree.

The prepared website source is built separately with `--website-source <source>`
and `--website-out <draft>`. The supplied source bytes must match the website
commit and digest in the basis. The draft removes unsupported values and links
this record. [comparison.md](comparison.md) lists the original values and their
replacement or removal, including each illustrative concept row. Website tests,
the website branch, second-provider review, merge and approved republication
remain under [the open acceptance issue](https://github.com/vamseeachanta/workspace-hub/issues/2115).
No website content is published by this run record.
