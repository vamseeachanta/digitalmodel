# Structural fatigue engine

The package `digitalmodel.structural.fatigue` computes fatigue damage in three
steps: an S-N curve gives the allowable cycles at a stress range, rainflow
counting turns a stress history into cycles, and Palmgren-Miner summation adds
the damage. Spectral methods give the damage rate straight from a stress power
spectral density (PSD).

Each number on this page comes from the code. `tests/docs/test_fatigue_engine_page.py`
runs the three examples below and fails when a printed number no longer matches
the code. Each number can also be worked by hand from the formula given with it.

**Data limits.** The inputs are textbook or synthetic values, not measured
data. A result here is a check of the engine, not a design approval.

## 1. S-N curve: DNV-RP-C203 curve D in air

```python
from digitalmodel.structural.fatigue import get_dnv_curve

curve = get_dnv_curve("D")
curve.get_allowable_cycles(100.0)
```

The library curve has log a1 = 12.164 and m1 = 3 above the knee at 1e7 cycles,
and log a2 = 15.606 and m2 = 5 below it.

| Stress range (MPa) | Formula | Allowable cycles |
|---|---|---|
| 100 | 10^12.164 / 100^3 | 1.459e6 |
| 40 | 10^15.606 / 40^5 | 3.942e7 |

Allowable cycles of curve D in air.

## 2. Rainflow count and Miner sum

The stress history is the ASTM E1049-85 rainflow example, scaled by 10 MPa:
-20, 10, -30, 50, -10, 30, -40, 40, -20 MPa.

```python
import numpy as np
from digitalmodel.structural.fatigue import LinearDamageAccumulation, rainflow_count

history = np.array([-2, 1, -3, 5, -1, 3, -4, 4, -2]) * 10.0
cycles = rainflow_count(history)
result = LinearDamageAccumulation().calculate_damage(cycles, curve)
```

| Range (MPa) | Count |
|---|---|
| 30 | 0.5 |
| 40 | 1.5 |
| 60 | 0.5 |
| 80 | 1.0 |
| 90 | 0.5 |

Rainflow cycles of the example history.

The Miner sum over curve D in air is D = sum(n / N) = 7.159e-7 for one pass of
the history.

## 3. Spectral fatigue: narrow-band method

The PSD is flat at 20,000 MPa²/Hz from 0.10 Hz to 0.12 Hz on 101 points. The
S-N curve is a single slope with log a = 12.164 and m = 3 and no cut-off.

```python
import numpy as np
from digitalmodel.structural.fatigue import PowerLawSNCurve
from digitalmodel.structural.fatigue.frequency_domain import NarrowBandMethod

single = PowerLawSNCurve("single slope", A=10**12.164, m=3.0, cutoff_cycles=np.inf)
frequency = np.linspace(0.10, 0.12, 101)
psd = np.full_like(frequency, 20000.0)
result = NarrowBandMethod().calculate_damage_rate(frequency, psd, single)
```

| Quantity | Formula | Value |
|---|---|---|
| Variance m0 (MPa²) | 20,000 x 0.02 | 400 |
| Zero up-crossing rate (Hz) | sqrt((0.12³ - 0.10³) / (3 x 0.02)) | 0.1102 |
| Damage rate (1/s) | rate x (2 sqrt(2 m0))^m x Γ(1 + m/2) / a | 1.817e-8 |
| Fatigue life (years of 365.25 days) | 1 / damage rate | 1.744 |

Narrow-band damage rate of the example PSD.

The package also has the Dirlik, Tovo-Benasciutti and single-moment methods
(`DirlikMethod`, `TovoBenasciuttiMethod`, `SingleMomentMethod`) and
`compare_frequency_methods`, which runs them on one PSD.

## Sources

- DNV-RP-C203, *Fatigue design of offshore steel structures*: the curve values
  above are those coded in `sn_curves.py`, which cites the October 2011 edition.
  The edition was not re-checked against the publisher's copy for this page
  (assumed).
- ASTM E1049-85, *Standard practices for cycle counting in fatigue analysis*:
  the example history and its cycle table are the standard's rainflow example
  (assumed; not re-checked against the publisher's copy).
- The narrow-band damage formula is the Rayleigh range distribution with a
  single-slope S-N curve; the code cites Metals 11 (2021), 1333.
