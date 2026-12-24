# Code sensitivity: one case through every code a module holds

`digitalmodel.code_sensitivity.code_sensitivity(module, inputs, code)` runs the same inputs through every code or edition that a module already holds. It returns, per code, the value and the verdict, the ratio to the chosen code, the lowest and highest values, the step that causes each difference, and whether any verdict changes. It calls existing functions only and adds no code rule. A code that answers another question for the case is shown with its reason and left out of the spread. The comparison does not say which code to use.

Run the workflow:

```bash
python -m digitalmodel examples/workflows/code-sensitivity/input.yml
```

The summary is written to `results/code_sensitivity/code_sensitivity_summary.json`.

## Worked example: pressure containment of one line pipe

The case is invented: a 508 × 22.2 mm X65 UOE line pipe with a 1.0 mm mill tolerance, no corrosion allowance, medium safety class, 10 MPa internal pressure and no external pressure. The chosen code is API RP 1111. Every row comes from `structural.analysis.wall_thickness.WallThicknessAnalyzer`.

<!-- table:start -->
| Code | Safety format | Utilisation | Pressure at utilisation 1 (MPa) | Ratio to chosen | Verdict | Main cause of the difference |
|---|---|---:|---:|---:|---|---|
| DNV-ST-F101 (factors of DNV-OS-F101, 2013) | partial factors (LRFD) | 0.3012 | 33.20 | 0.875 | passes | characteristic burst resistance |
| DNV-OS-F101 (January 2000, amended October 2005) | partial factors (LRFD) | 0.3012 | 33.20 | 0.875 | passes | characteristic burst resistance |
| API RP 1111 | one design or usage factor (WSD) | 0.3442 | 29.05 | 1.000 (chosen) | passes | - |
| ASME B31.8 | one design or usage factor (WSD) | 0.3531 | 28.32 | 1.026 | passes | not separable: the function reports the design value only |
| ASME B31.4 | one design or usage factor (WSD) | 0.3531 | 28.32 | 1.026 | passes | not separable: the function reports the design value only |
| ISO 13623 | one design or usage factor (WSD) | 0.3534 | 28.30 | 1.027 | passes | design factor |
| PD 8010-2 | one design or usage factor (WSD) | 0.3531 | 28.32 | 1.026 | passes | not separable: the function reports the design value only |
| DNV-ST-F201 | partial factors (LRFD) | 0.3012 | 33.20 | not comparable | passes | riser code; the case is a pipeline (zone = pipeline) |
| API RP 2RD | one design or usage factor (WSD) | 0.3715 | 26.92 | not comparable | passes | riser code; the case is a pipeline (zone = pipeline) |
| API STD 2RD | one design or usage factor (WSD) | 0.3096 | 32.30 | not comparable | passes | riser code; the case is a pipeline (zone = pipeline) |
<!-- table:end -->

Table 1. Containment utilisation at 10 MPa for each code of the wall-thickness module. With no external pressure the utilisation is proportional to the pressure, so the fourth column is the pressure at which each code reaches utilisation 1. The riser codes are shown and left out of the spread.

![Utilisation per code; the chosen code is dark, comparable codes grey, codes that are not comparable hatched](code-sensitivity-pressure-containment.svg)

Figure 1. Containment utilisation per code at 10 MPa. Labels give the ratio to the chosen code.

The comparable codes span 0.3012 (DNV-ST-F101) to 0.3534 (ISO 13623), a ratio of 1.173. No verdict changes at 10 MPa. At 30 MPa the F101 row passes at 0.904 and the five WSD rows fail; the result then lists them under `codes_with_another_verdict`.

The F101 row differs from API RP 1111 mainly in the characteristic burst resistance (43.45 against 40.35 MPa): F101 uses the wall after the mill tolerance and the lower of the yield and tensile terms. Its factors then reduce the resistance to 33.20 MPa. The analyser takes the given pressure as the incidental pressure (factor 1.0). The code-variation study divided by 1.10 to state a design pressure of 30.2 MPa; that conversion is the only difference from the study.

## Codes the modules cannot run

Each module lists the codes of the code-variation study that it cannot run, with the missing function named. A module with fewer than two runnable codes refuses and names them: on-bottom stability (DNV-RP-F109 only), VIV screening (DNV-RP-F105 only; EN 1991-1-4 is not comparable) and tubular joints (API RP 2A-WSD only). `digitalmodel.code_sensitivity.PENDING` lists the multi-code modules without an entry yet, with the reason.

## Agreement with the code-variation study

| Module | Case | Study | Module function | Difference explained |
|---|---|---:|---:|---|
| pressure_containment | API RP 1111 line pipe | 29.05 MPa | 29.05 MPa | none |
| pressure_containment | DNV-ST-F101 medium class | 30.2 MPa | 30.18 MPa after the study's 1.10 | incidental against design pressure |
| collapse | API RP 1111, factor 0.6 | 16.39 MPa | 16.39 MPa | none |
| collapse | DNV-ST-F101 low class | 20.4 MPa | 20.4 MPa | none |
| sn_fatigue | DNV-RP-C203 class D, 50 MPa, 16 mm | 12.9 million cycles | 12.92 million cycles | none |
| sn_fatigue | API RP 2A-WSD WJ, 50 MPa, 16 mm | 43.2 million cycles | 43.17 million cycles | none |
| sn_fatigue | BS 7608 class TJ | 24.2 million cycles | no function | the library holds no TJ curve |
| mooring_strength | API RP 2SK intact, dynamic | 5000 kN | 5000 kN | none |
| mooring_strength | DNV-OS-E301 (2010) class 1 and 2 | 4110 and 5530 kN | 4105 and 5530 kN | rounding to three figures |
| mooring_strength | DNV-OS-E301 (2021) at 0.95 of the breaking strength | 4184 kN | 4184 kN | the capacity is a caller input |
| cathodic_protection | DNV-RP-B401, 100 m², 20 years | 973 kg | 973 kg | none |
| cathodic_protection | ISO 15589-2 | 662 kg | 973 kg | the study used the 2004 values by hand; the module's constants differ (issue 4276) |

Table 2. Module values against the figure data of the code-variation study (19 December 2026). `tests/code_sensitivity/test_code_sensitivity.py` asserts each row.

To rebuild Table 1 and Figure 1 from `input.yml`, run `python examples/workflows/code-sensitivity/build_example.py`.
