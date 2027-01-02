# 66 kV dynamic array cable inputs

At an assumed bend radius of 3.0 m, the 1000 mm² reference design falls
0.053525 m short of its model minimum bend radius (MBR). The 300 and 630 mm²
designs have positive radius margins. Actual curvature, allowable tension,
fatigue, seabed contact and design acceptance are **not established**.
Screening result. Verify with a qualified engineer before use.

## Scope and provenance

[Source revisions and locators](sources.yml) pin the IEA Wind Task 49
intermediate depth array (fe881630, lines 833–1009) and the FAD-Toolset
property model (487f901e). The data retain selected model inputs in SI and
factor out the common arrangement. Each row identifies the dynamic cable
type. Its conductor area selects the matching dynamic configuration and
bend stiffener. The static cable beyond the submarine joint is excluded.

These are separate designs from the [cross-section catalogue](../cross_sections/power_cable_source_catalogue.yaml).
The 630 mm² size alone cannot establish an EI for the tension-dependent curves
of Janocha et al. (2024), Fig. 12(b), or for the two indicative COREWIND
D3.1 (2020), Table 3.3-2 designs. No standard qualification is implied.

## Worked checks

The Task 49 template (lines 272–273) labels EA and EI in kN and kN·m².
The populated rows name `getCableProps` and store its scaled outputs.
**Assumed** units for those rows are N and N·m². The loader reproduces the
values within a relative tolerance of 1e-12 using FAD `cable_properties.py`
lines 68 and 113–126 with `cableProps_default.yaml` lines 53–60.
This checks transcription and units. Physical validation is not established.

For 630 mm², D = 3√630 + 108.7 = 183.9994024 mm.
EI = 0.00876 D² − 2.053 D + 123.64 = 42.4658604 kN·m²,
consistent with 42465.860390790636 in Task 49 line 883.
MBR = 0.015 D = 2.7599910 m. At 2.5 m the margin is −0.259991 m.

| Conductor (mm²) | EI (kN·m²) | MBR (m) | Margin at 2.5 m | At 3.0 m | At 3.5 m |
|---:|---:|---:|---:|---:|---:|
| 300 | 19.916109 | 2.409923 | +0.090077 | +0.590077 | +1.090077 |
| 630 | 42.465860 | 2.759991 | −0.259991 | +0.240009 | +0.740009 |
| 1000 | 68.729187 | 3.053525 | −0.553525 | −0.053525 | +0.446475 |

Table 1. Imposed radius minus model MBR in metres. Three margins are negative.
The comparison uses unrounded inputs. Other cases remain incomplete.

Each 486 m dynamic end spans 300 m in 300 m water depth. A 4 m
polyurethane stiffener tapers from 0.70 to 0.38 m diameter at the platform.
Two equivalent buoyancy modules have centres at 339.5 ± 64.5/2 =
307.25 and 371.75 m along the cable from end A (FAD `dynamic_cable.py`
lines 876–877). The 64.5 m module length and 5.99 m³ displaced volume are
model inputs. Individual hardware dimensions and net uplift are not established.

## Equivalent buoyancy section

`equivalent_buoyancy_sections(case, module_density_kg_m3=...)` follows FAD
`dynamic_cable.py` `calcEquivBuoyancy` (lines 303–318): the two modules are
spread over L = (2 − 1) × 64.5 = 64.5 m about the 339.5 m midpoint, giving
bare cable of 307.25 m, the buoyed section of 64.5 m and bare cable of
114.25 m. For 630 mm² the equivalent diameter is
√(4 × 2 × 5.99 / (π × 64.5) + 0.1839994²) = 0.519945 m. With the Task 49
`buoy_0` density of 0 (line 979) the buoyed weight is −1587.99 N/m.
The caller supplies the module density; it is not in the catalogue.
Module net uplift and buoyed-section stiffness are not established.

## Generate the nine cases

```python
from digitalmodel.parametrics.case_spec import dump_yaml
from digitalmodel.subsea.umbilicals.array_cable_cases import expand_cases

cases = expand_cases(bend_radii_m=[2.5, 3.0, 3.5])
dump_yaml(cases, "array-cables.yml")
```

Run `python -m pytest tests/subsea/umbilicals/test_array_cable_cases_7296.py`
in the test environment to reproduce the matrix and check the YAML.
