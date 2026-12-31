"""Durable workflow: spectral fatigue from a stress RAO and a wave spectrum.

The ``spectral_fatigue`` workflow takes a stress response PSD directly. In
practice a project has a stress transfer function (RAO) ``H(f)`` -- stress per
unit wave amplitude at a structural hot spot -- and a sea state described by a
parametric wave spectrum, not the stress PSD itself. This workflow closes that
gap with the standard linear (quasi-static / frequency-domain) transfer:

    S_stress(f) = |H(f)|**2 * S_wave(f)          [MPa**2 / Hz]

S_wave(f) is generated from (Hs, Tp) by the in-repo DNV-RP-C205 wave spectra
(JONSWAP default; Pierson-Moskowitz / Bretschneider), H(f) is interpolated onto
the spectral grid, and the integrated stress moments are handed to the tested
``spectral_fatigue`` damage chain (spectral moments -> Dirlik / narrow-band /
Wirsching-Light / Benasciutti-Tovo -> DNV-RP-C203 S-N -> damage accumulated over
sea states by occurrence). This generalises the fixed-gain screening already
baked into the spectral-fatigue atlas (``parametric.generate`` uses a constant
``stress_gain_MPa_per_m``; here the gain is the frequency-dependent RAO).

Reference: DNV-RP-C205 (wave spectra), DNV-RP-F204 / DNV-RP-C203 Sec. 4
(frequency-domain fatigue from a stress transfer function).
"""

from __future__ import annotations

from typing import Any

from digitalmodel.common.validate import finite, non_negative_values, positive
from digitalmodel.fatigue.spectral_fatigue import _MAX_LOG10_INTERCEPT, SpectralMoments
from digitalmodel.hydrodynamics.wave_spectra import RESPONSE_FREQ_MAX, RESPONSE_N_POINTS
from digitalmodel.spectral_fatigue.workflow import router as spectral_fatigue_router

_SPECTRA = {"jonswap", "pierson_moskowitz", "bretschneider"}
GRID_TOLERANCE = 0.01
RESOLUTION_TOLERANCE = 0.001
QUADRATURE_ORDER = 16


def router(cfg: dict) -> dict:
    """Screen nonempty RAO locations and sea states with positive life and DFF.

    S-N slope and log10 intercept are positive, with intercept at most 30.
    Wave and RAO domains are specified in _stress_psd_from_rao. Occurrences
    follow the spectral workflow's annual fractions in [0, 1].
    """
    settings = cfg.get("rao_spectral_fatigue") or {}
    locations = _locations(settings)
    curve = settings.get("sn_curve")
    if not isinstance(curve, dict):
        raise ValueError("sn_curve must be a mapping")
    method = settings.get("method", "dirlik")
    slope = _positive(curve, "slope", "sn_curve.slope")
    intercept = _positive(curve, "log_intercept", "sn_curve.log_intercept")
    if intercept > _MAX_LOG10_INTERCEPT:
        raise ValueError(f"sn_curve.log_intercept must be log10(a) <= {_MAX_LOG10_INTERCEPT:g}")

    # Build a spectral_fatigue-schema config: convert each (RAO, wave spectrum)
    # into stress moments, then delegate to the tested damage chain.
    sf_locations: list[dict[str, Any]] = []
    coverage_by_location: list[list[float]] = []
    grid_by_location: list[list[float]] = []
    for location in locations:
        location_id = str(location.get("id", location.get("name", "location")))
        rao_freq = location.get("rao_frequency_Hz")
        rao_stress = location.get("rao_stress_MPa_per_m")
        sea_states_out: list[dict[str, Any]] = []
        extrapolated_fractions = []
        grid_changes: list[float] = []
        resolution_changes: list[float] = []
        for sea_state in _sea_states(location, location_id):
            wave = _wave_spectrum(sea_state, location_id)
            moments, extrapolated_fraction, resolution, grid = _checked_response(
                rao_freq, rao_stress, wave, location_id, slope, method,
            )
            grid_changes.append(max(resolution, grid))
            resolution_changes.append(resolution)
            state: dict[str, Any] = {"_rao_moments": moments}
            if "occurrence_fraction" in sea_state:
                state["occurrence_fraction"] = sea_state["occurrence_fraction"]
            sea_states_out.append(state)
            extrapolated_fractions.append(extrapolated_fraction)
        sf_locations.append({
            "id": location_id, "sea_states": sea_states_out,
            "quadrature_damage_changes": resolution_changes,
            "grid_qualified": (max(resolution_changes) < RESOLUTION_TOLERANCE
                               and max(grid_changes) < GRID_TOLERANCE),
        })
        coverage_by_location.append(extrapolated_fractions)
        grid_by_location.append(grid_changes)

    sf_settings = {
        "design_life_years": _positive(settings, "design_life_years", "design_life_years"),
        "dff": _positive(settings, "dff", "dff"),
        "method": method,
        "sn_curve": {"slope": slope, "log_intercept": intercept},
        "output_dir": settings.get("output_dir", "results"),
        "locations": sf_locations,
    }

    inner = dict(cfg)
    inner["basename"] = "spectral_fatigue"
    inner["spectral_fatigue"] = sf_settings
    inner.pop("rao_spectral_fatigue", None)
    inner = spectral_fatigue_router(inner)

    result = dict(inner["spectral_fatigue"])
    result["wave_to_stress_transfer"] = "S_stress(f) = |H(f)|**2 * S_wave(f)"
    result["rao_continuation"] = "constant_endpoint"

    result["wave_grid"] = {
        "freq_max_rad_s": RESPONSE_FREQ_MAX,
        "n_points": RESPONSE_N_POINTS,
        "doubling_damage_change_limit": GRID_TOLERANCE,
        "quadrature_order": QUADRATURE_ORDER,
        "quadrature_damage_change_limit": RESOLUTION_TOLERANCE,
    }
    for summary, location, fractions, changes in zip(
        result["locations"], sf_locations, coverage_by_location, grid_by_location, strict=True
    ):
        summary["extrapolated_stress_variance_fractions"] = fractions
        # Maximum of the resolution, spacing and cutoff changes per sea state.
        summary["grid_doubling_damage_changes"] = changes
        summary["quadrature_damage_changes"] = location["quadrature_damage_changes"]
        summary["grid_qualified"] = location["grid_qualified"]
    cfg["rao_spectral_fatigue"] = result
    cfg["screening_status"] = inner["screening_status"]
    return cfg


def _stress_psd_from_rao(
    rao_freq: list[float],
    rao_stress: list[float],
    wave_spectrum: dict[str, Any],
    location_id: str,
    freq_max: float = RESPONSE_FREQ_MAX,
    n_points: int = RESPONSE_N_POINTS,
    order: int = QUADRATURE_ORDER,
) -> tuple[SpectralMoments, float]:
    """Integrate the stress PSD and return angular moments and out-of-band share.

    Frequencies in Hz increase strictly. Gains in MPa/m and frequencies are
    finite, nonnegative, equal-length lists with at least two entries. Hs and
    Tp are positive, JONSWAP gamma is in [1, 7]. The angular cutoff is positive,
    the wave grid has at least two points and the quadrature order is positive.
    """
    import numpy as np
    from scipy.integrate import trapezoid

    from digitalmodel.fatigue.spectral_fatigue import compute_spectral_moments

    rao_freq, rao_stress = _stress_rao(rao_freq, rao_stress, location_id)
    freq_max = positive("freq_max", freq_max)
    n_points = positive("n_points", n_points)
    order = positive("order", order)
    if not n_points.is_integer() or n_points < 2 or not order.is_integer():
        raise ValueError("n_points and order must be integers with n_points >= 2")
    grid = {"freq_max": freq_max, "n_points": int(n_points)}

    kind = str(wave_spectrum.get("type", "jonswap")).strip().lower()
    if kind not in _SPECTRA:
        raise ValueError(
            f"{location_id} wave_spectrum.type must be one of {sorted(_SPECTRA)}; got {kind!r}"
        )
    hs = _positive(wave_spectrum, "Hs", f"{location_id} wave_spectrum.Hs")
    tp = _positive(wave_spectrum, "Tp", f"{location_id} wave_spectrum.Tp")

    spectra = _shape_capturing_spectra()
    gamma = _number(wave_spectrum.get("gamma", 3.3), f"{location_id} wave_spectrum.gamma")
    if kind == "jonswap":
        omega, s_omega = spectra.jonswap(hs=hs, tp=tp, gamma=gamma, **grid)
    elif kind == "pierson_moskowitz":
        omega, s_omega = spectra.pierson_moskowitz(hs=hs, tp=tp, **grid)
    else:
        omega, s_omega = spectra.bretschneider(hs=hs, tp=tp, **grid)

    f_hz = omega / (2.0 * np.pi)  # rad/s -> Hz
    s_wave_hz = s_omega * 2.0 * np.pi  # m^2*s (per rad/s) -> m^2/Hz

    lo = max(rao_freq[0], f_hz[0])
    hi = min(rao_freq[-1], f_hz[-1])
    if lo >= hi:
        raise ValueError(
            f"{location_id} RAO band [{rao_freq[0]:g}, {rao_freq[-1]:g}] Hz has no "
            f"positive-width overlap with wave grid [{f_hz[0]:g}, {f_hz[-1]:g}] Hz"
        )
    if min(rao_stress) == max(rao_stress):
        # Preserve exact parity with fixed-gain screening on the wave grid.
        psd = rao_stress[0]**2 * s_wave_hz
        moments = compute_spectral_moments(f_hz, psd)
        below = np.append(f_hz[f_hz < lo], lo)
        above = np.insert(f_hz[f_hz > hi], 0, hi)
        tails = trapezoid(np.interp(below, f_hz, psd), below)
        tails += trapezoid(np.interp(above, f_hz, psd), above)
    else:
        # Integrate smooth panels only. The peak switches JONSWAP sigma,
        # and each knot can change the slope of the stress transfer.
        edges = np.union1d(f_hz, [*rao_freq, 1.0 / tp])
        edges = edges[(edges >= f_hz[0]) & (edges <= f_hz[-1])]
        nodes, weights = np.polynomial.legendre.leggauss(int(order))
        half = np.diff(edges)[:, None] / 2
        f = edges[:-1, None] + half * (1 + nodes)
        w = 2 * np.pi * f
        raw = spectra.raw_shape
        # Keep the generator's Hs normalisation fixed across quadrature orders.
        scale = (hs**2 / 16) / spectra.spectral_moment(omega, raw(omega), n=0)
        gain = np.interp(f, rao_freq, rao_stress)
        mass = gain**2 * raw(w) * scale * (2 * np.pi * half * weights)
        moments = SpectralMoments(
            m0=mass.sum(), m1=(mass * w).sum(),
            m2=(mass * w**2).sum(), m4=(mass * w**4).sum(),
        )
        # The overlap boundaries are panel edges, even for sub-grid bands.
        tails = mass[(edges[1:] <= lo) | (edges[:-1] >= hi)].sum()

    positive(f"{location_id} stress variance", moments.m0)
    return moments, min(float(tails / moments.m0), 1.0)


def _shape_capturing_spectra():
    """A WaveSpectra that keeps the unnormalised shape it renormalised to Hs.

    The generators pass their closed-form shape S(omega) to
    ``_normalize_to_significant_height``; keeping it (``raw_shape``) lets the
    RAO points between wave points take the spectrum's own density rather
    than a linear interpolation, without a second copy of the formulas. The
    generated grid and densities are unchanged.
    """
    from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra

    class _ShapeCapture(WaveSpectra):
        raw_shape = None

        def _normalize_to_significant_height(self, frequencies, spectrum, hs, tp=None,
                                             raw_shape=None):
            self.raw_shape = raw_shape
            return super()._normalize_to_significant_height(
                frequencies, spectrum, hs, tp=tp, raw_shape=raw_shape)

    return _ShapeCapture()


def _checked_response(
    rao_freq: list[float],
    rao_stress: list[float],
    wave_spectrum: dict[str, Any],
    location_id: str,
    sn_slope: float,
    method: str = "dirlik",
) -> tuple[SpectralMoments, float, float, float]:
    """Check a positive slope and supported estimator on the same RAO domain.

    Compare independent Gauss rules at fixed Hs normalisation. Separately
    halve the wave spacing and double the cutoff. Only damage ratios enter
    the check, so the common S-N intercept cancels.
    """
    from digitalmodel.spectral_fatigue.workflow import METHODS

    slope = positive("sn_slope", sn_slope)
    name = str(method).strip().lower()
    if name not in METHODS:
        raise ValueError(f"rao_spectral_fatigue method must be one of {sorted(METHODS)}")
    estimator = METHODS[name]
    n, k = RESPONSE_N_POINTS, QUADRATURE_ORDER
    responses = [
        _stress_psd_from_rao(rao_freq, rao_stress, wave_spectrum, location_id,
                             RESPONSE_FREQ_MAX * cutoff, points, order)
        for cutoff, points, order in ((1, n, k), (1, n, k // 2), (1, 2 * n - 1, k), (2, 2 * n, k))
    ]
    base, check, spacing, cutoff = [
        positive("annual damage", estimator(moments, slope, 12.0).damage_per_year)
        for moments, _ in responses
    ]
    resolution = abs(check / base - 1)
    grid = max(abs(spacing / base - 1), abs(cutoff / base - 1))
    moments, fraction = responses[0]
    return moments, fraction, resolution, grid


def _stress_rao(
    freq: list[float], stress: list[float], location_id: str,
) -> tuple[list[float], list[float]]:
    """Validate equal nonnegative lists with at least two increasing frequencies."""
    if not isinstance(freq, list) or not isinstance(stress, list):
        raise ValueError(
            f"{location_id} needs list rao_frequency_Hz and rao_stress_MPa_per_m"
        )
    if len(freq) != len(stress) or len(freq) < 2:
        raise ValueError(
            f"{location_id} rao_frequency_Hz and rao_stress_MPa_per_m must be equal-length (>=2)"
        )
    freq = non_negative_values(f"{location_id} rao_frequency_Hz", freq)
    stress = non_negative_values(f"{location_id} rao_stress_MPa_per_m", stress)
    if freq.ndim != 1 or stress.ndim != 1:
        raise ValueError("rao_frequency_Hz and rao_stress_MPa_per_m must be one-dimensional")
    if any(b <= a for a, b in zip(freq, freq[1:])):
        raise ValueError(f"{location_id} rao_frequency_Hz must be strictly increasing")
    return freq.tolist(), stress.tolist()


def _number(value: Any, label: str) -> float:
    try:
        return finite(label, value)
    except TypeError as exc:
        raise ValueError(f"{label} must be a finite number") from exc


def _locations(settings: dict[str, Any]) -> list[dict[str, Any]]:
    locations = settings.get("locations")
    if not isinstance(locations, list) or not locations:
        raise ValueError("rao_spectral_fatigue locations must be a non-empty list")
    if not all(isinstance(loc, dict) for loc in locations):
        raise ValueError("locations entries must be mappings")
    return locations


def _sea_states(location: dict[str, Any], location_id: str) -> list[dict[str, Any]]:
    sea_states = location.get("sea_states")
    if not isinstance(sea_states, list) or not sea_states:
        raise ValueError(f"{location_id} sea_states must be a non-empty list")
    if not all(isinstance(state, dict) for state in sea_states):
        raise ValueError(f"{location_id} sea_states entries must be mappings")
    return sea_states


def _wave_spectrum(sea_state: dict[str, Any], location_id: str) -> dict[str, Any]:
    wave_spectrum = sea_state.get("wave_spectrum")
    if not isinstance(wave_spectrum, dict):
        raise ValueError(f"{location_id} sea_state needs a wave_spectrum mapping")
    return wave_spectrum


def _positive(source: dict[str, Any], name: str, label: str) -> float:
    value = source.get(name)
    if value is None:
        raise ValueError(f"{label} is required")
    value = _number(value, label)
    if value <= 0.0:
        raise ValueError(f"{label} must be positive")
    return value
