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

## Worked case: 40 t padeye (r4)

[`code-spread-40t.html`](../lifting/code-spread-40t.html) is built by
`examples/code_sensitivity/padeye_spread.py`. The code values are unchanged from r1:
DNVGL-ST-N001 (2016-06) gives a governing utilisation of 0.86366 (PASS) and DNV 2.7-3 (2011-05)
gives 1.4358 (FAIL); the dynamic factor is the largest differing step.

**r4: the FEA capacity is established.** An elastic-plastic MAPDL solve of the same half model,
1 mm mesh and pin contact, with a bilinear plate (yield 355 MPa, tangent modulus 21 MPa = E/10000,
small displacement; the pin stays elastic), takes the N001 load by force and then drives the pin
6 mm further, past collapse. `padeye_fea.limit_load` reads the plateau of the load-displacement
curve.

| Quantity | N001 load 925.3 kN | 2.7-3 load 1260.5 kN |
|---|---|---|
| Limit load P_L, 1 mm mesh (kN) | 1452 | 1452 |
| ASME VIII-2 5.2.3, U = 1.5 P / P_L, 1.5S = fy = 355 MPa | 0.956 PASS | 1.302 FAIL |
| ASME VIII-2 5.2.3, 1.5S = 1.5 Su/2.4 = 293.75 MPa (Su 470 MPa), P_L 1203 kN | 1.154 FAIL | 1.572 FAIL |
| Same P_L with the code's material factor, U = P (fy/S) / P_L | 0.733 | 1.021 |
| Code formula, governing check | 0.864 PASS (tear-out) | 1.436 FAIL (bearing) |

Table: FEA capacity of r4. The limit load changes by under 0.01 % from the 2 mm to the 1 mm mesh
and by 0.5 % with a zero tangent modulus; the curve is flat to 0.05 % over the last 1 mm of pin
travel. The 293.75 MPa run gives a limit load in the ratio of the yields to 0.1 %.

At collapse the head above the hole shears out on two plastic bands from the hole flanks to the
edge of the head; the net section stays below 0.5 % plastic strain. So the FEA collapse mode is
the codes' tear-out. ASME takes S = min(Su/2.4, Sy/1.5): whether 1.5S is fy or 1.5 Su/2.4 depends on
the tensile strength of the steel, which digitalmodel does not hold, so both are solved and
reported. The N001 pass by 5.2.3 holds only when Su is at least 568 MPa; 2.7-3 fails either way.
The page adds the code-spread bar chart (`padeye_fea.spread_svg`), the load-displacement curve
(`padeye_fea.curve_svg`), both hand-written SVG from `results.json`, and a two-panel contour
(von Mises at the N001 load, plastic strain at collapse) with the check lines marked.

`examples/code_sensitivity/padeye_fea_run.py --part plastic` writes the decks, solves them one at
a time in batch MAPDL and writes the `plastic` block of `results.json` and `contour.png`; `--part
elastic` re-solves the r3 linear ladder. Result files are not committed.

r3 added a dimensioned sketch on page 1 (`padeye_fea.sketch_svg`, hand-written SVG) and the linear
elastic FEA, kept on page 2 as a screen:

| Quantity (pin contact, 1 mm mesh) | N001 load 925.3 kN | 2.7-3 load 1260.5 kN |
|---|---|---|
| Tear-out line Pm / Pm+Pb (MPa) | 277.1 / 470.4 | 345.5 / 556.1 |
| Net section Pm / Pm+Pb (MPa) | 159.3 / 403.2 | 215.5 / 544.5 |
| Peak von Mises in the plate (MPa) | 636.7 | 857.6 |
| Peak contact pressure (MPa), contact half-angle | 584.5, 29 deg | 680.4, 33 deg |
| Utilisation, ASME VIII-2 5.2.2 format, S = code stress limit | 1.016 | 1.229 |

Table: FEA values of r3. Pm and Pm+Pb are von Mises values of the linearised stress. The last
refinement (2 mm to 1 mm) changes each value by 0.63 % or less.

The r3 utilisation is a screen in the 5.2.2 format with the code stress limit as S. The elastic
peak exceeds yield (355 MPa), so it is not a capacity; the r4 limit load is. 5.2.4 and DNV-RP-C208
remain not run. A cosine bearing pressure under-predicts the tear-out Pm+Pb by 45 % against the
pin-contact model.

`render_report` takes the optional `picture` (`Figure`), `fea_detail` (`FeaDetail`),
`preparation` and `improvements` keywords; a page that omits them renders as before.

## Tests

`tests/code_sensitivity/test_report_template.py` renders one case of every registered module
with two or more codes and checks the page order, the answer, the blank sign-off, every code
value on page 2 and the unchanged result. It also checks the padeye FEA placeholder and FE input,
a supplied solved row, row validation, escaping, the workflow output, that no table cell uses an
exponent and that the committed padeye r4 matches its example script byte for byte.
`tests/code_sensitivity/test_padeye_fea.py` checks the deck loads (linear and elastic-plastic),
the linearisation, the CSV reader, the limit-load and interpolation rules on synthetic curves, the
sketch and both charts, that the committed decks match the generator, that both committed ladders
converge with balanced reactions, that the 293.75 MPa limit load scales with the yield, and that
the committed page quotes the results with no raw floats. No solver runs in these tests.

The wave example (`docs/domains/wave/code-spread-example.html`) is left at r1. Regenerating it on
RDS02 changes the last digit of one full-precision step (2064417.6987599614 to 2064417.698759962 N m)
because of floating-point differences between machines, with calculation code identical to main.
