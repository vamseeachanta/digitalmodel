# Hull wastage screening validation for #2202

**The synthetic survey requires monitoring at the deck.** Both hull-girder
moduli, the neutral-axis area and the specified stiffened panel pass. The
bottom grid contains one scattered pit. This record verifies screening
arithmetic and workflow integration. It does not qualify a ship for service.

## Reproduction

Use the [example TM report and inputs](../../../examples/workflows/hull-wastage-screen/README.md).
The [numeric record](../../../examples/workflows/hull-wastage-screen/reference/hull-wastage.json)
and [HTML report](../../../examples/workflows/hull-wastage-screen/reference/hull-wastage.html)
are synthetic snapshots. The registered workflow writes fresh results separately.
[Survey tests](../../../tests/asset_integrity/hull_wastage_screen/test_survey.py)
derive the reference values without calling a second copy of the application.
The [engine test](../../../tests/workflows/test_durable_workflows.py) runs
`test_workflow_registry[hull-wastage-screen]` on a fresh copy of both inputs.

## Hand check

For the deck the as-built 13.0 mm includes a voluntary 1.0 mm and a corrosion
addition of 1.4 mm. The 11.1 mm reading represents 1.9 mm diminution. Deducting
0.1 mm uncertainty leaves 11.0 mm, just 0.4 mm above renewal. The 0.5 mm
reserve ends at 11.1 mm. The lower boundary belongs to the monitoring band
and the upper boundary passes. The reserve does not reduce renewal thickness.

The section is 2 m deep. Symmetry places the neutral axis 1 m above the keel.
Two 1 m horizontal strips have centroid offsets of 1 m. The paired 0.2 m webs
have offsets of 0.9 m. The central 0.6 m web has zero offset. For each rectangle
add its own centroidal inertia and its area times the squared offset.
The gross thickness is 0.012 m throughout. The current plate and web thicknesses
are 0.011 and 0.010 m. Dividing each inertia by 1 m gives both moduli.
The middle web contributes 0.6 m times 0.010 m at both measured and target
thickness, so equality passes.

The panel combines 1,000 × 11 mm plating and a 200 × 10 mm flat bar. At
2,000 mm span, the simply supported plate has two square half waves. The
elastic coefficient of 4 with E = 200,000 MPa and Poisson ratio 0.3 gives
87.48880092 MPa at 11 mm. Applied compression is 10 MPa and the material
factor is 1. The plate governs at both thicknesses, so the retained capacity
is the square of 11/13. The [panel solver record](../plate-buckling/panel-buckling-validation-2026-06-26.md)
covers the underlying section and tripping calculations.

| Quantity | Hand result | Workflow result | Absolute difference at shown precision |
| --- | ---: | ---: | ---: |
| Deck renewal / lower bound (mm) | 10.6 / 11.0 | 10.6 / 11.0 | 0 |
| Gross deck and bottom modulus (m³) | 0.0281202880 | 0.0281202880 | 0 |
| Current deck and bottom modulus (m³) | 0.0254335552 | 0.0254335552 | 0 |
| Retained modulus fraction | 0.9044557142 | 0.9044557142 | 0 |
| Neutral-zone area (m²) | 0.006 | 0.006 | 0 |
| Panel area (mm²) | 13000 | 13000 | 0 |
| Governing utilization | 0.1143003435 | 0.1143003435 | 0 |
| Retained capacity fraction | 0.7159763314 | 0.7159763314 | 0 |
| Bottom intensity, one cell of ten | 10% | 10% | 0 |

The bottom grid has nine readings of 11 mm and one of 9.5 mm. Only the latter
falls below the 9.9 mm detector threshold. The remaining 9.5 mm exceeds the
8.0 mm renewal floor. A separate percentage-family check uses 12 mm original
and 8 mm renewal. Exactly 9 mm passes, 8.99 mm requires monitoring and
7.99 mm requires renewal.

## Basis and limitations

- [CSR BC&OT, Part 1 Ch 13 Sec 2](https://rulesexplorer-docs.bureauveritas.com/documents/nr606/jan2025/606-NR_2025-01.pdf)
  uses the gross offered section. See the [bounded method](hull-wastage-screen-method.md)
  for edition provenance and [ClassNK's public text](https://www.classnk.or.jp/hp/pdf/rules/amendments/e-Amendments/15.02.27/393_part_csr-b-t%28establishment%29_e.pdf#page=660)
  for an independent check of the reference basis. [UR Z7 §1.2.8](https://iacs.s3.af-south-1.amazonaws.com/wp-content/uploads/2022/05/22163704/URZ-1.pdf#page=18)
  supplies the separate percentage practice. Confirm survey scope and edition.
- [Rec. 84 Rev.1](https://www.iims.org.uk/wp-content/uploads/2021/06/Container-ships.-Guidelines-for-Surveys-Assessment-and-Repair-of-Hull-Structures.pdf#page=26)
  gives container-ship repair guidance. The numeric scattered-pitting reference
  comes from [UR Z10.4 Rev.18 §§1.2.16 and 8.2](https://iacs.s3.af-south-1.amazonaws.com/wp-content/uploads/2023/08/10152538/ur_z104rev18-1.pdf#page=34)
  for double-hull oil tankers. The grid classifier estimates area coverage.
  The detector fraction is a software setting. The screen grants no local pit
  allowance and cannot establish cross-section averages or survey coverage.
- [NACA TN 3781, equations 1 and 20](https://ntrs.nasa.gov/api/citations/19930084505/downloads/19930084505.pdf)
  provides the elastic benchmark. Buckling is an additional strength screen.
  No combined-load, inelastic plate or classification approval is implied.
- No vessel dataset, calibrated gauging tolerance or independent class review
  was used. The formulas above are hand arithmetic on synthetic inputs. The
  [example guide](../../../examples/workflows/hull-wastage-screen/README.md)
  lists the selectable limits and exclusions.
