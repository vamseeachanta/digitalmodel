# Arc-flash exposure at two clearing times

At 480 V the reduced current of 25.244 kA governs the example below.
It takes 319 ms to clear, giving **12.705 cal/cm²** at 609.6 mm.
Using only the 61.3 ms normal-current operating point would give
2.769 cal/cm². Check both times against the protective-device curve.

Screening result. Verify with a qualified engineer before use.
PPE category is not established from exposure alone. NFPA 70E-2024
§130.5(F)–(G) is the assumed locator for the distinction between the
incident-energy and category methods. No equipment or work authorization
decision follows from the calculation.

## Reproduce the two examples

```python
from digitalmodel.power.protection.arc_flash import arc_flash_incident_energy

medium = arc_flash_incident_energy(
    15, 4.16, 104, "VCB", 914.4,
    {"normal": 0.197, "reduced": 0.223}, [762, 1143, 508],
)
low = arc_flash_incident_energy(
    45, 0.48, 32, "VCB", 609.6,
    {"normal": 0.0613, "reduced": 0.319}, [610, 610, 254],
)
for result in (medium, low):
    print(result["cases"], result["governing_energy_case"],
          result["incident_energy_cal_per_cm2"], result["arc_flash_boundary_mm"])
```

The [public example checks](https://github.com/LiaungYip/arcflash/blob/2a4bd82c6cbbef533f6d7e8f120e212e91a4f7cf/arcflash/ieee_1584/tests/test_example_calcs.py)
give the comparison values. IEEE 1584-2018 §4.2, equations (1)–(25) and
Annex D locators are assumed from that public implementation. The
[tests](../../../tests/power/protection/test_arc_flash_1584_8056.py) check
current, energy and boundary to 0.001 relative error for each operating point.

* **D.1, 4.16 kV.** The normal case gives 12.152 J/cm² and 1606 mm.
  For the reduced case, the fraction between reference voltages is
  (4.16 − 2.7) / (14.3 − 2.7) = 0.125862. Using the published rounded
  intermediates, 13.018 + 0.125862 × (15.602 − 13.018) = 13.343 J/cm².
  The separate boundary interpolation gives
  1678 + 0.125862 × (1884 − 1678) = 1703.93 mm against 1704.19 mm
  with unrounded inputs.
* **D.2, 480 V.** The reduced case gives 53.156 J/cm².
  Dividing by 4.184 J/cal gives 12.705 cal/cm². At the 1.2 cal/cm²
  boundary, 609.6 × (53.156 / 5.0208)^(1/1.598) gives 2669 mm.
  Doubling the normal operating time with all other inputs held fixed
  doubles 11.585 to 23.170 J/cm², still below the reduced case.

## Limits

Three-phase AC at 50 or 60 Hz is assumed. For vertical conductors in a box
(VCB), enter the enclosure width, height and depth in mm. Width must cover
at least four gaps. This screen rejects widths or heights over 1244.6 mm
instead of capping the entered dimensions. Working distance starts at 305 mm.
For 0.208 through 0.6 kV the current range is 0.5 to 106 kA and the gap
range is 6.35 to 76.2 mm. Above 0.6 through 15 kV the ranges are 0.2 to
65 kA and 19.05 to 254 mm. A single clearing time assumes both currents
clear together. A device curve is needed to establish that assumption.

From 0.208 to 15 kV the open-air configurations VOA and HOA are also
accepted, with no enclosure and a correction factor of 1. The
[open-air tests](../../../tests/power/protection/test_arc_flash_open_air_8056.py)
compare 14 rows of the IEEE 1584 spreadsheet results published in the same
public repository, for both currents, to 0.001 relative error. VCBB and HCB
are refused. A voltage, current, gap or distance within 1e-9 relative of a
range limit counts as on that limit.

Above 15 kV only the open-air Lee fallback is available (VOA or HOA,
no box and one time). Inshaw and Wilson (2004), equations (9) and (11),
give the comparison used by the Lee tests. Arcing current is not established
by that method.
