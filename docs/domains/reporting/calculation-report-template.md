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
DNVGL-ST-N001 (2016-06) gives a governing utilisation of 0.8637 (PASS) and DNV 2.7-3 (2011-05)
gives 1.436 (FAIL); the dynamic factor is the largest differing step. r5 prints every
number to four significant figures (see the [number style](../lifting/code-spread-report.md#number-style)); no value changed.

**r4: an elastic-plastic FEA comparison, with no code verdict.** An elastic-plastic MAPDL solve
of the same half model, 1 mm mesh and pin contact, with a bilinear plate (yield 355 MPa as the case
input, tangent modulus 21 MPa = E/10000, small displacement; the pin stays elastic), takes the N001
load by force and then drives the pin 6 mm further in 150 substeps. All substeps converge.
`padeye_fea.limit_load` takes the largest load on the curve, P_L, and accepts it only when that
load and every load over the last 1 mm of pin travel lie within 0.5 % of each other. On the 1 mm
run the largest load is the last sample, at 6.5998 mm.

| Quantity | N001 load 925.3 kN | 2.7-3 load 1260 kN |
|---|---|---|
| Largest load on the curve P_L, 1 mm mesh (kN) | 1452 | 1452 |
| Ratio 1.5 P / P_L, 1.5S = fy = 355 MPa | 0.956 | 1.302 |
| Ratio 1.5 P / P_L, 1.5S = 1.5 Su/2.4 = 293.75 MPa (Su 470 MPa), P_L 1203 kN | 1.154 | 1.572 |
| P_L 1451.91 kN at 355 MPa with the code's material factor, U = P (fy/S) / P_L | 0.733 | 1.021 |
| Code formula, governing check | 0.864 PASS (tear-out) | 1.436 FAIL (bearing) |

Table: FEA readings of r4. The FEA rows are conditional comparisons in the ASME VIII-2 5.2.3
format, not 5.2.3 results: 5.2.3 asks for elastic-perfectly plastic material at 1.5S and the load
at nonconvergence, while this model uses a 21 MPa tangent and its own stopping rule, and no
allowable stress or load combination for this lift is established. Only the code rows carry a
verdict. The largest load changes by under 0.01 % from the 2 mm to the 1 mm mesh and by 0.5 % with
a zero tangent modulus (2 mm). Both 1 mm curves end at their largest load; the 2 mm
zero-tangent check peaks at 1444.76 kN at 5.78 mm and ends 0.80 mm later 0.04 % lower, within the
flatness test. The 293.75 MPa run has one mesh (1 mm), so its mesh change is not
verified; its largest load, 1203 kN, is below the 2.7-3 design load, so it gives a ratio but no
reading at that load. Its largest load is in the ratio of the yields to 0.1 %.

At the end of the solve the plastic strain gathers in two bands from the hole flanks to the edge of
the head; the pattern is read as the head starting to shear out between them (a model interpretation,
not a recorded collapse: the 1 mm curve ends at its largest load). The largest sampled plastic strain on
the net section is 0.43 %; on the tear-out line 9 of 21 sampled points pass 0.2 %, about 41 % of
the length with the crossings interpolated. As a model interpretation, the mechanism matches the
codes' tear-out.

ASME VIII-2 Class 2 takes S = min(Su/2.4, Sy/1.5) (assumed class; Class 1 uses Su/3.0 and is not
considered). Su/2.4 starts to govern below Su = 2.4 x 355 / 1.5 = 568 MPa, where the N001 ratio is already 0.956. Scaling P_L in proportion to 1.5S, an estimate (only 355 and
293.75 MPa were solved), puts the N001 ratio at 1 near Su = 568 x 1387.94 / 1451.91 = 543 MPa; at
Su = 550 MPa the estimate is P_L = 1405.9 kN and a ratio of 0.987. Yield 355 MPa is the case
assumption: EN 10025-2 gives S355 a minimum yield of 335 MPa for a 50 mm plate (40 to 63 mm), and
with it the estimate is P_L = 1451.91 x 335 / 355 = 1370.1 kN, below the factored N001 load of
1387.94 kN, whatever the Su. digitalmodel holds no Su for this steel.
The page adds the code-spread bar chart (`padeye_fea.spread_svg`), the load-displacement curve
(`padeye_fea.curve_svg`), both hand-written SVG from `results.json`, and a two-panel contour
(von Mises at the N001 load, plastic strain at the end of the solve) with the check lines marked;
the white line in panel (a) is drawn at 354 MPa, 1 MPa below yield.

`examples/code_sensitivity/padeye_fea_run.py --part plastic` writes the decks, solves them one at
a time in batch MAPDL and writes the `plastic` block of `results.json` and `contour.png`; `--part
elastic` re-solves the r3 linear ladder. Result files are not committed.

r3 added a dimensioned sketch on page 1 (`padeye_fea.sketch_svg`, hand-written SVG) and the linear
elastic FEA, kept on page 2 as a screen:

| Quantity (pin contact, 1 mm mesh) | N001 load 925.3 kN | 2.7-3 load 1260 kN |
|---|---|---|
| Tear-out line Pm / Pm+Pb (MPa) | 277.1 / 470.4 | 345.5 / 556.1 |
| Net section Pm / Pm+Pb (MPa) | 159.3 / 403.2 | 215.5 / 544.5 |
| Peak von Mises in the plate (MPa) | 636.7 | 857.6 |
| Peak contact pressure (MPa), contact half-angle | 584.5, 29 deg | 680.4, 33 deg |
| Utilisation, ASME VIII-2 5.2.2 format, S = code stress limit | 1.016 | 1.229 |

Table: FEA values of r3. Pm and Pm+Pb are von Mises values of the linearised stress. The last
refinement (2 mm to 1 mm) changes each value by 0.63 % or less.

The r3 utilisation is a screen in the 5.2.2 format with the code stress limit as S. The elastic
peak exceeds yield (355 MPa), so it is not a capacity; the r4 largest load is a model value, not a code capacity. 5.2.4 and DNV-RP-C208
remain not run. A cosine bearing pressure under-predicts the tear-out Pm+Pb by 45 % against the
pin-contact model.

`render_report` takes the optional `picture` (`Figure`), `fea_detail` (`FeaDetail`),
`preparation` and `improvements` keywords; a page that omits them renders as before.

## One-page structural calculation (#6791)

`digitalmodel.code_sensitivity.structural_calc.render_structural_calc(title, checks, ...)` uses the
same CSS, table and number style for the report stage of the structural workflow. Page 1 holds the
answer, the governing case, up to 12 `Check` rows and a blank sign-off. Each row shows code and FE
utilisation side by side with the standard, edition and clause. Failed and unevaluated rows come
first. The largest supplied utilisation governs. Check the print layout for unusually long labels.

Any failed check gives FAIL. Otherwise an unevaluated check gives NOT_EVALUATED. An empty group
also gives `overall_status([]) == "NOT_EVALUATED"`. PASS requires a utilisation for each check,
all supplied utilisations at most 1 before conversion to float, and a standard, edition and clause
for each check. The placeholders `missing` and `not established` cannot support PASS.

The appendix holds the inputs with drawing revision and load source, model, mesh convergence,
equilibrium checks, twin comparison, excluded peaks and run receipts. Absent or headers-only tables,
absent cells, None, NaN, pandas NA/NaT and blank text read `missing`. Revision 0 reads `0`.
Exclusions and receipts may be iterables, including generators. Each excluded peak needs a value
in MPa and a reason. `write_structural_calc` takes an HTML path and adds a PDF where
`reporting.pdf` finds a renderer.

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
