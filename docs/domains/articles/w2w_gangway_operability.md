# Screening a walk-to-work gangway

For each peak period the screen reports the first significant wave height
at which an operating limit is reached, the limiting motion and the wave
heading. It checks the supplied headings separately. A sea state passes
only below every crossing. A zero response has no finite crossing.

## Revision history

| Revision | Date | Change and reason |
|---|---|---|
| 1 | 2026-12-17 | Require an equipment inclination input, correct slew geometry and clarify the significant-amplitude screen. |

## Inputs

Use two displacement `RAOSet` objects on identical frequency and heading
grids. Express both in the same right-handed frame with x pointing from
pedestal to landing and z up. Supply translations in m/m, rotations in
degrees/m and phase lags in degrees, all per unit wave amplitude. Reference
both sets to the same incident wave, including spatial phase differences.
Give the vector from each body's RAO origin to the nominal landing.

```python
from digitalmodel.marine_ops.w2w_gangway import (
    GangwayEnvelope, LandingPoint, compute_relative_rao, gangway_operability_table,
)
from digitalmodel.orcaflex.weather_window import ScatterDiagram

def screen(sov, spar):
    point = LandingPoint(sov_xyz_m=(20, 0, 0), floater_xyz_m=(-5, 0, 12))
    motion = compute_relative_rao(sov, spar, point)
    equipment = GangwayEnvelope(
        nominal_length_m=20, telescope_min_m=17, telescope_max_m=22,
        slew_deg=5, heave_comp_m=0.55, max_velocity_mps=0.46,
        max_acceleration_mps2=3, inclination_deg=10,
    )
    scatter = ScatterDiagram(hs_bins=[1, 2, 3], tp_bins=[6, 12],
                             occurrences=[[10, 15], [20, 30], [15, 10]])
    return gangway_operability_table(
        scatter, equipment, motion, hs_timeseries=[2, 2, 2, 2, 2],
        tp_timeseries=[12, 11, 6, 6, 12], time_step_hours=1.5,
    )
```

## Synthetic service operation vessel and spar

The [fixture](../../../tests/marine_ops/w2w_gangway/fixtures/sov_spar_scenario.yml)
uses constant in-phase responses for a hand check. SOV heave of 1.1 m/m
and pitch of 0.01 rad/m at a 20 m arm give 0.9 m/m at the tip. Subtracting
spar heave of 0.4 m/m gives 0.5 m/m. The significant vertical amplitude is
twice the standard deviation, or 0.25 Hs. The 0.55 m allowance is reached
at Hs = 2.20 m. Faster tracking governs in the shorter waves.

| Tp (s) | Hs crossing (m) | Governing motion | Hs 1 m | Hs 2 m | Hs 3 m |
|---:|---:|---|---|---|---|
| 6 | 1.38 | Velocity | Pass | Stop | Stop |
| 12 | 2.20 | Heave | Pass | Pass | Stop |

Pass describes significant single-amplitude demand (2σ). For a narrow-band
response, about 13.5% of cycles exceed this amplitude; it is not an extreme
excursion criterion.

The passing cells account for 10 + 15 + 30 of 100 observations, or 55%.
The separate time series gives windows of 3 and 1.5 hours. The scatter
uses upper bin edges. Persistence uses actual paired observations and is
omitted when no chronological series is provided.

## Basis and limits

Each complex point response is translation plus rotation crossed with
the lever arm. The difference drives axial travel, slew and heave about
a horizontal deployment. Ramp inclination uses pedestal-to-target height.
Slew uses the lateral tip offset, length times sine of the slew angle, up
to 90°. Inclination uses the small-angle approximation. Velocity and acceleration use
twice the square root of the second and fourth moments of the summed
three-axis displacement spectra.

The marine operations JONSWAP grid uses gamma 3.3 and an upper cutoff of
eight times peak frequency. The calculation rejects more than 1% of wave
variance or a checked response moment outside the RAO band under constant
edge extrapolation. Check RAO resolution and high-frequency sensitivity,
particularly for acceleration.

[DNV-ST-0358](../../../knowledge/wikis/engineering-standards/wiki/standards/dnv-st-0358.md)
is the citation basis for the operating envelope. Inclination is a required
equipment input with no assumed standard value or cap. Use approved operating
travel after safety reserves. The example equipment limits are
synthetic. This linear screen estimates compensation demand. It cannot
establish extreme excursions, residual tip error, controller performance
under §7.2.9 or transfer authorisation.
