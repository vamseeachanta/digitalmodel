"""Bottom-up wind farm workflow built from shared physics layers.

Each module is one layer that other workflows can import on its own:

* :mod:`.atmosphere`  air density and the vertical wind profile (shear).
* :mod:`.resource`    wind statistics from a measured series: Weibull fit,
  direction sectors and the joint speed and direction table.
* :mod:`.power_curve` turbine power and thrust curves, density correction and
  energy from a series or a Weibull distribution.
* :mod:`.wake`        engineering wake models (Jensen/Katic top hat and the
  Bastankhah and Porte-Agel Gaussian) and the farm power table.
* :mod:`.wake_validation` the wake models against measured row power at
  Lillgrund, a farm not used for tuning.
* :mod:`.waves`       linear (Airy) wave kinematics and the Morison load on a
  vertical cylinder. Reuses the dispersion solver in
  :mod:`digitalmodel.subsea.pipeline.free_span.wave_velocity`.
* :mod:`.monopile`    screening monopile sizing: mudline moment, wall
  thickness, first natural frequency against the 1P and 3P bands, steel mass.
* :mod:`.monopile_checks` tapered wall, lateral and axial soil capacity, pile
  head rotation and wave fatigue, from the geotechnical and fatigue packages.
* :mod:`.installation` installation campaign time from an hourly sea-state
  series, using the weather-window persistence code in
  :mod:`digitalmodel.weather_window.workflow`.
* :mod:`.costing`     bottom-up capital cost from quantities and the
  levelised cost of energy, with a cross-check through
  :mod:`digitalmodel.floating_wind.economics`.
* :mod:`.workflow`    the chain from site metocean and turbine data to farm
  energy yield and cost; ``python -m digitalmodel.wind_energy`` runs it.

All methods are screening level and use public data only. Results need
checking by a qualified engineer before use.
"""

from __future__ import annotations

__all__ = [
    "atmosphere",
    "resource",
    "power_curve",
    "wake",
    "wake_validation",
    "waves",
    "monopile",
    "monopile_checks",
    "installation",
    "costing",
    "workflow",
]
