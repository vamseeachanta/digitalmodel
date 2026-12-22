# Calculation report template (code spread and FEA capacity)

Every `code_sensitivity` module renders through one template:
`digitalmodel.code_sensitivity.report.render_report(result, references=None, fea=None, revision=None)`.
`write_report(result, path, ...)` writes the same HTML as one self-contained UTF-8/LF file.
The YAML workflow writes it when `outputs.report_html` is set (`outputs.report_revision`
labels the issue). The template consumes the existing result; it does not rerun or change
any calculation.

## Layout

| Page | Content |
|---|---|
| 1 | Title and revision; **Answer** (chosen code value and verdict, the other comparable codes, the conclusion and the FEA status); inputs with coverage flags; chosen code and basis; other codes with ratio and differing step; blank Prepared / Checked / Approved / Date |
| 2 | Capacity side by side: every code value of page 1 and every FEA or other capacity row, with verdict, ratio to the chosen code and status or evidence; the methods with acceptance values and clauses; how a solved FE result enters the report |
| Appendix | Spread note, input evidence, full per-code working, exclusions and any FE input prepared for the case |

Table: page order of the template. Page 1 prints on one A4 page for the padeye, berth line
and free-span VIV examples (headless Edge, A4, 100 %, no headers or footers).

## FEA capacity rows

`digitalmodel.code_sensitivity.fea_capacity.CapacityRow` is one capacity basis other than the
registry's code functions: an FEA method (`kind="FEA"`) or a code that digitalmodel does not
hold (`kind="code not held in digitalmodel"`). A row has a value only with `evidence` naming
the program, run and file or hash. Without a value, `status` names the missing evidence and
the verdict is not established. The template never computes, averages or ranks these rows.

`capacity_rows(module)` holds the registered rows. `fea=None` uses them, `fea=[...]` replaces
them with the caller's rows, and `fea=()` lists none. A module with no registered rows states
on page 1 that no FEA method is registered.

To report a solved FE result from ANSYS, CalculiX, SACS or another program:

```python
from digitalmodel.code_sensitivity.fea_capacity import FEA, CapacityRow
from digitalmodel.code_sensitivity.report import write_report

row = CapacityRow(FEA, "ASME BPVC VIII-2 (2021) Part 5, 5.2.3 limit-load analysis",
                  "Elastic-perfectly-plastic FE, yield 1.5S", "1.5 x design load combination (Table 5.4)",
                  "ANSYS Mechanical", value=0.71, verdict=True,
                  evidence="MAPDL 2024 R2, run 12, mesh ladder 10/5/2.5 mm, result sha256 ...")
write_report(result, "padeye.html", fea=[row], revision="r3")
```

The value and evidence above are placeholders that show the call, not a result.

## Worked case: 40 t padeye (r2)

[`code-spread-40t.html`](../lifting/code-spread-40t.html) is built by
`examples/code_sensitivity/padeye_spread.py`. The code values are unchanged from r1:
DNVGL-ST-N001 (2016-06) gives a governing utilisation of 0.86366 (PASS) and DNV 2.7-3 (2011-05)
gives 1.4358 (FAIL); the dynamic factor is the largest differing step.

FEA capacity is not established for this case. No solved FE model exists: the padeye FE chains
in digitalmodel need MAPDL (licensed) or CalculiX, and neither runs on the build machine. Page 2
lists the methods so that the missing capacity is visible:

| Basis | Acceptance (values with clause) | digitalmodel tool |
|---|---|---|
| ASME BPVC VIII-2 (2021) Part 5, 5.2.2 elastic stress analysis | Pm <= S; PL <= 1.5S; PL + Pb <= 1.5S; PL + Pb + Q <= S_PS (5.2.2, 5.5.6) | `solvers.calculix.stress_linearization` on supplied FE stresses |
| ASME BPVC VIII-2 (2021) Part 5, 5.2.3 limit-load analysis | 1.5 x design load combination (Table 5.4) | none |
| ASME BPVC VIII-2 (2021) Part 5, 5.2.4 elastic-plastic analysis | 2.4 x design load combination, global criterion (Table 5.5) | none |
| DNV-RP-C208, DNV-ST-0378 | not held in digitalmodel; take from the edition applied | none |
| Linear elastic screen (not a capacity) | peak von Mises / chosen code allowable stress | `ansys.padeye.generate_padeye_apdl` |
| ASME BTH-1 (2023), 3-3.3 (code, not FEA) | Nd = 2.00 Category A, 3.00 Category B (3-1.3) | none |

Table: FEA and other capacity bases listed for the padeye. Values are given with their clause
only and should be confirmed against the edition applied. S for the plate steel is not listed in
ASME Section II Part D, so S is an engineering input for the ASME rows.

The report includes the MAPDL input that `generate_padeye_apdl` writes for the case (SHA-256 in
the report). It uses the chosen code's design load and allowable stress on a rectangular plate
2R wide and 3R high with the pin hole at R from the top. The input is prepared, not solved, and
one mesh level does not establish convergence.

## Tests

`tests/code_sensitivity/test_report_template.py` renders one case of every registered module
with two or more codes and checks the page order, the answer, the blank sign-off, every code
value on page 2 and the unchanged result. It also checks the padeye FEA placeholder and FE input,
a supplied solved row, row validation, escaping, the workflow output and that the committed
padeye r2 matches its example script byte for byte.

The wave example (`docs/domains/wave/code-spread-example.html`) is left at r1. Regenerating it on
RDS02 changes the last digit of one full-precision step (2064417.6987599614 to 2064417.698759962 N m)
because of floating-point differences between machines, with calculation code identical to main.
