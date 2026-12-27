# ABOUTME: Paris-law crack growth (da/dN = C DeltaK^m) integrated directly with
# ABOUTME: numpy: SIF with geometry factors, inspection intervals, growth plots.
"""
Crack growth analysis using Paris' law.

Provides functions for:
- Paris' law numerical integration (crack size vs cycles)
- Stress intensity factor (SIF) calculation with geometry corrections
- Inspection interval estimation per fracture mechanics principles
- Crack growth curve plotting

Reference: BS 7910:2019, Section 8 — Assessment of flaws by fracture mechanics.
"""

import math
from dataclasses import dataclass

import numpy as np
import pandas as pd
from digitalmodel.common.inputs import require_inputs

#: 1 MPa*sqrt(m) in N/mm^1.5.
N_MM15_PER_MPA_SQRT_M = math.sqrt(1000.0)


@dataclass(frozen=True)
class Bs7910Law:
    """Fatigue crack growth law ``da/dN = A dK^m`` with one or two stages.

    Constants are in the BS 7910 units (mm/cycle, N/mm^1.5). ``stages`` holds
    (A, m) per stage, lower stage first. Growth below the threshold is not
    covered: no threshold is applied.
    """

    stages: tuple
    level: str
    r_range: str
    environment: str
    source: str

    @property
    def transition_dk(self):
        """Intersection of the two stages (N/mm^1.5), or None for one stage."""
        if len(self.stages) == 1:
            return None
        (a1, m1), (a2, m2) = self.stages
        return (a2 / a1) ** (1.0 / (m1 - m2))

    def rate(self, delta_k):
        """Growth rate (m/cycle) at ``delta_k`` (MPa*sqrt(m))."""
        dk = np.asarray(delta_k, dtype=float) * N_MM15_PER_MPA_SQRT_M
        if np.any(~np.isfinite(dk)) or np.any(dk <= 0):
            raise ValueError("delta_k must be positive and finite")
        a, m = self.stages[0]
        rate = a * dk**m
        if len(self.stages) == 2:
            a2, m2 = self.stages[1]
            rate = np.where(dk > self.transition_dk, a2 * dk**m2, rate)
        rate = rate * 1e-3
        return float(rate) if rate.ndim == 0 else rate

    def paris_constants(self):
        """(C, m) in m/cycle and MPa*sqrt(m), as :func:`paris_law_life` takes.

        Single-stage laws only.
        """
        if len(self.stages) != 1:
            raise ValueError("a two-stage law has no single pair of Paris constants")
        a, m = self.stages[0]
        return a * 1e-3 * N_MM15_PER_MPA_SQRT_M**m, m


_DEVINE = (
    "BS 7910 as quoted by Devine et al. (2026), Fatigue Fract Eng Mater Struct, "
    "https://strathprints.strath.ac.uk/97396/"
)
_TWI = (
    "BS 7910 as quoted by Johnston (TWI), Fatigue crack growth rate of modern "
    "grade S355 steel, Table 1"
)

#: BS 7910 steel laws whose constants were checked against an open publication.
#: The standard itself was not consulted; its other rows are not included.
BS7910_LAWS = {
    "air_simplified_upper": Bs7910Law(
        ((5.21e-13, 3.0),), "mean + 2 SD", "R < 0.5", "air", _DEVINE + " Table 3"
    ),
    "air_two_stage_upper": Bs7910Law(
        ((4.37e-26, 8.16), (6.77e-13, 2.88)),
        "mean + 2 SD", "R < 0.5", "air", _DEVINE + " Table 4",
    ),
    "air_two_stage_mean_high_r": Bs7910Law(
        ((4.80e-18, 5.10), (5.86e-13, 2.88)), "mean", "R >= 0.5", "air", _TWI
    ),
    "seawater_free_corrosion_mean_high_r": Bs7910Law(
        ((5.37e-14, 3.42), (5.67e-7, 1.11)),
        "mean", "R >= 0.5", "seawater, free corrosion", _TWI,
    ),
}


def stress_intensity_factor(stress_range, crack_size, geometry="through_thickness", Y=1.12):
    """Compute stress intensity factor range DeltaK.

    DeltaK = Y * Delta_sigma * sqrt(pi * a)

    Parameters
    ----------
    stress_range : float
        Applied stress range Delta_sigma (MPa).
    crack_size : float or array-like
        Crack half-length *a* (m).
    geometry : str
        Geometry type: 'through_thickness', 'surface', or 'embedded'.
        Adjusts the geometry correction factor Y.
    Y : float
        Explicit geometry correction factor. Used when geometry='through_thickness'.
        For 'surface' and 'embedded', Y is overridden by standard values.

    Returns
    -------
    float or ndarray
        Stress intensity factor range DeltaK (MPa*sqrt(m)).
    """
    require_inputs(stress_range=(stress_range, 'nonnegative'), Y=(Y, 'positive'))  # #5364
    crack_size = np.asarray(crack_size, dtype=float)

    if geometry == "through_thickness":
        y_factor = Y  # user-supplied or default 1.12
    elif geometry == "surface":
        y_factor = 1.12  # semi-elliptical surface crack (simplified)
    elif geometry == "embedded":
        y_factor = 2.0 / np.pi  # ~0.637 — penny-shaped embedded crack
    else:
        raise ValueError(
            f"Unknown geometry '{geometry}'. "
            "Supported: 'through_thickness', 'surface', 'embedded'."
        )

    delta_k = y_factor * stress_range * np.sqrt(np.pi * crack_size)
    return float(delta_k) if delta_k.ndim == 0 else delta_k


def paris_law_life(C, m, delta_K, a_initial, a_critical, da_step=None, *, threshold=0.0):
    """Integrate Paris' law from initial to critical crack size.

    Each sampled interval delegates to the threshold-aware ``growth_life``
    API used by FE screening. Constant and piecewise-linear DeltaK are
    integrated analytically; a callable is approximated linearly at the
    supplied depth increments. This does not qualify near-threshold behaviour.

    Parameters
    ----------
    C : float
        Paris' law coefficient (units consistent with m, MPa, sqrt(m)).
    m : float
        Paris' law exponent.
    delta_K : float or callable
        If float: constant SIF range used throughout (MPa*sqrt(m)).
        If callable: ``delta_K(a)`` returns DeltaK for crack size *a*.
    a_initial : float
        Initial crack size (m).
    a_critical : float
        Critical crack size at failure (m).
    da_step : float, optional
        Fixed crack increment (m). The default uses 1000 logarithmically
        spaced intervals to resolve rapid early changes in growth rate.
    threshold : float, optional
        Nonnegative DeltaK cutoff (MPa*sqrt(m)); equality arrests growth.

    Returns
    -------
    cycles_to_failure : float
        Total cycles N from a_initial to a_critical. Arrival exactly at the
        threshold endpoint is finite if its integral converges; arrest before
        a_critical or a divergent integral returns infinity.
    history : pd.DataFrame
        Columns: crack_size (m), cycles (cumulative N), da_dN (m/cycle).
        On arrest, ends at the actual arrest depth with zero growth rate;
        cumulative cycles are infinite only for a divergent integral.
    """
    from digitalmodel.asset_integrity.assessment.fe_crack_growth import growth_life, scalar

    try:
        a_initial = scalar(a_initial, "a_initial", positive=True)
    except ValueError as error:
        raise ValueError("a_initial must be positive and finite.") from error
    a_critical = scalar(a_critical, "a_critical", positive=True)
    if a_initial >= a_critical:
        raise ValueError("a_initial must be less than a_critical.")

    if da_step is None:
        # geomspace pins both endpoints, including exact arrival at threshold.
        depths = iter(np.geomspace(a_initial, a_critical, 1001)[1:])
    else:
        da_step = scalar(da_step, "da_step", positive=True)
    law = dict(
        c=C,
        m=m,
        threshold=threshold,
        e_ratio=1.0,
        threshold_rule="unchanged",
        basis="Caller-supplied Paris parameters",
    )

    # Make delta_K callable if scalar
    if callable(delta_K):
        _dk_func = delta_K
    else:
        _dk_val = scalar(delta_K, "delta_K")
        def _dk_func(a):
            return _dk_val

    a = a_initial
    N = 0.0
    records = []
    dk = _dk_func(a)

    while a < a_critical:
        end = float(next(depths)) if da_step is None else min(a + da_step, a_critical)
        if end <= a:
            raise ValueError("da_step cannot advance the crack depth")
        dk_end = _dk_func(end)
        segment = growth_life([[a, dk], [end, dk_end]], law)
        records.append({
            "crack_size": a, "cycles": N,
            "da_dN": C * dk**m if dk > threshold else 0.0,
        })
        if segment["status"] == "ARRESTED":
            elapsed = segment["cycles_to_arrest"]
            arrest_cycles = math.inf if elapsed is None else N + elapsed
            if segment["arrest_a_m"] > a:
                records.append({
                    "crack_size": segment["arrest_a_m"],
                    "cycles": arrest_cycles, "da_dN": 0.0,
                })
            target_cycles = (
                arrest_cycles
                if end == a_critical and segment["cycles"] is not None
                else math.inf
            )
            return target_cycles, pd.DataFrame(records)
        N += segment["cycles"]
        a, dk = end, dk_end

    # Final point at critical size
    da_dN_final = C * dk**m
    records.append({"crack_size": a_critical, "cycles": N, "da_dN": da_dN_final})

    history = pd.DataFrame(records)
    return N, history


def inspection_interval(
    C,
    m,
    stress_range,
    a_initial,
    a_critical,
    a_detectable,
    geometry="through_thickness",
    safety_factor=2.0,
):
    """Compute recommended inspection interval based on fracture mechanics.

    Parameters
    ----------
    C, m : float
        Paris' law material constants.
    stress_range : float
        Applied stress range Delta_sigma (MPa).
    a_initial : float
        Initial crack size (m).
    a_critical : float
        Critical crack size at failure (m).
    a_detectable : float
        Minimum crack size detectable by inspection (m).
    geometry : str
        Crack geometry type (see :func:`stress_intensity_factor`).
    safety_factor : float
        Safety factor applied to detectable life.  Default 2.0.

    Returns
    -------
    dict
        Keys:
        - total_life: cycles from a_initial to a_critical
        - detectable_life: cycles from a_detectable to a_critical
        - inspection_interval: detectable_life / safety_factor
        - total_history: DataFrame of full crack growth history
        - detectable_history: DataFrame from a_detectable onward
    """
    from digitalmodel.common.validate import finite

    safety_factor = finite("safety_factor", safety_factor)
    if safety_factor < 1:
        raise ValueError("safety_factor must be at least 1")
    if a_detectable < a_initial:
        raise ValueError("a_detectable must be >= a_initial.")
    if a_detectable >= a_critical:
        raise ValueError("a_detectable must be < a_critical.")

    def _dk(a):
        return stress_intensity_factor(stress_range, a, geometry=geometry)

    total_life, total_history = paris_law_life(
        C, m, _dk, a_initial, a_critical
    )
    detectable_life, detectable_history = paris_law_life(
        C, m, _dk, a_detectable, a_critical
    )

    return {
        "total_life": total_life,
        "detectable_life": detectable_life,
        "inspection_interval": detectable_life / safety_factor,
        "total_history": total_history,
        "detectable_history": detectable_history,
    }


def crack_growth_curve_plot(history_df, ax=None):
    """Plot crack size vs cycles from a growth history DataFrame.

    Parameters
    ----------
    history_df : pd.DataFrame
        Must contain columns 'crack_size' and 'cycles' (from :func:`paris_law_life`).
    ax : matplotlib.axes.Axes, optional
        Axes to plot on.  If None a new figure is created.

    Returns
    -------
    matplotlib.axes.Axes
    """
    import matplotlib.pyplot as plt

    if ax is None:
        _, ax = plt.subplots(figsize=(8, 5))

    ax.plot(
        history_df["cycles"],
        history_df["crack_size"] * 1000,  # m -> mm for readability
        linewidth=1.5,
    )
    ax.set_xlabel("Cycles N")
    ax.set_ylabel("Crack size (mm)")
    ax.set_title("Crack Growth — Paris' Law")
    ax.grid(True, alpha=0.3)
    return ax
