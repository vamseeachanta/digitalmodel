"""Durable workflow: spectral fatigue from a stress RAO and a wave spectrum.

The ``spectral_fatigue`` workflow takes a stress response PSD directly. In
practice a project has a stress transfer function (RAO) ``H(f)`` -- stress per
unit wave amplitude at a structural hot spot -- and a sea state described by a
parametric wave spectrum, not the stress PSD itself. This workflow closes that
gap with the standard linear (quasi-static / frequency-domain) transfer:

    S_stress(f) = |H(f)|**2 * S_wave(f)          [MPa**2 / Hz]

S_wave(f) is generated from (Hs, Tp) by the in-repo DNV-RP-C205 wave spectra
(JONSWAP default; Pierson-Moskowitz / Bretschneider), H(f) is interpolated onto
the spectral grid, and the resulting stress PSD is handed to the tested
``spectral_fatigue`` damage chain (spectral moments -> Dirlik / narrow-band /
Wirsching-Light / Benasciutti-Tovo -> DNV-RP-C203 S-N -> damage accumulated over
sea states by occurrence). This generalises the fixed-gain screening already
baked into the spectral-fatigue atlas (``parametric.generate`` uses a constant
``stress_gain_MPa_per_m``; here the gain is the frequency-dependent RAO).

Reference: DNV-RP-C205 (wave spectra), DNV-RP-F204 / DNV-RP-C203 Sec. 4
(frequency-domain fatigue from a stress transfer function).
"""

from __future__ import annotations

import math
from typing import Any

from digitalmodel.common.validate import finite
from digitalmodel.fatigue.spectral_fatigue import _MAX_LOG10_INTERCEPT
from digitalmodel.spectral_fatigue.workflow import router as spectral_fatigue_router

_SPECTRA = {"jonswap", "pierson_moskowitz", "bretschneider"}
# Points per RAO interval on the response grid at the first level. The router
# doubles them until the damage changes by less than RESOLUTION_TOLERANCE.
KNOT_SUBDIVISIONS = 16
MAX_KNOT_SUBDIVISIONS = 1024
RESOLUTION_TOLERANCE = 0.001  # relative damage change between successive levels


def router(cfg: dict) -> dict:
    settings = cfg.get("rao_spectral_fatigue") or {}
    locations = _locations(settings)
    curve = settings.get("sn_curve")
    if not isinstance(curve, dict):
        raise ValueError("sn_curve must be a mapping")
    slope = _positive(curve, "slope", "sn_curve.slope")
    intercept = _positive(curve, "log_intercept", "sn_curve.log_intercept")
    if intercept > _MAX_LOG10_INTERCEPT:
        raise ValueError(f"sn_curve.log_intercept must be log10(a) <= {_MAX_LOG10_INTERCEPT:g}")

    # Build a spectral_fatigue-schema config: convert each (RAO, wave spectrum)
    # into a stress PSD, then delegate to the tested damage chain.
    sf_locations: list[dict[str, Any]] = []
    coverage_by_location: list[list[float]] = []
    grid_by_location: list[list[float]] = []
    for location in locations:
        location_id = str(location.get("id", location.get("name", "location")))
        rao_freq, rao_stress = _stress_rao(location, location_id)
        sea_states_out: list[dict[str, Any]] = []
        extrapolated_fractions = []
        grid_changes: list[float] = []
        for sea_state in _sea_states(location, location_id):
            wave = _wave_spectrum(sea_state, location_id)
            method = _method_name(settings)
            parts, resolution_change = _resolved_subdivisions(
                rao_freq, rao_stress, wave, location_id, slope, method,
            )
            grid_changes.append(max(resolution_change, _grid_doubling_change(
                rao_freq, rao_stress, wave, location_id, slope, method, parts,
            )))
            frequency_hz, stress_psd, extrapolated_fraction = _stress_psd_from_rao(
                rao_freq, rao_stress, wave, location_id, knot_subdivisions=parts,
            )
            state: dict[str, Any] = {"frequency_Hz": frequency_hz, "stress_psd_MPa2_Hz": stress_psd}
            if "occurrence_fraction" in sea_state:
                state["occurrence_fraction"] = sea_state["occurrence_fraction"]
            sea_states_out.append(state)
            extrapolated_fractions.append(extrapolated_fraction)
        sf_locations.append({
            "id": location_id, "sea_states": sea_states_out,
            "grid_qualified": all(change < GRID_TOLERANCE for change in grid_changes),
        })
        coverage_by_location.append(extrapolated_fractions)
        grid_by_location.append(grid_changes)

    sf_settings = {
        "design_life_years": _positive(settings, "design_life_years", "design_life_years"),
        "dff": _positive(settings, "dff", "dff"),
        "method": settings.get("method", "dirlik"),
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
    from digitalmodel.hydrodynamics.wave_spectra import RESPONSE_FREQ_MAX, RESPONSE_N_POINTS

    result["wave_grid"] = {
        "freq_max_rad_s": RESPONSE_FREQ_MAX,
        "n_points": RESPONSE_N_POINTS,
        "doubling_damage_change_limit": GRID_TOLERANCE,
        "rao_subdivision_change_limit": RESOLUTION_TOLERANCE,
    }
    for summary, location, fractions, changes in zip(
        result["locations"], sf_locations, coverage_by_location, grid_by_location, strict=True
    ):
        summary["extrapolated_stress_variance_fractions"] = fractions
        # Maximum of the resolution, spacing and cutoff changes per sea state.
        summary["grid_doubling_damage_changes"] = changes
        summary["grid_qualified"] = location["grid_qualified"]
    cfg["rao_spectral_fatigue"] = result
    cfg["screening_status"] = inner["screening_status"]
    return cfg


def _stress_psd_from_rao(
    rao_freq: list[float],
    rao_stress: list[float],
    wave_spectrum: dict[str, Any],
    location_id: str,
    freq_max: float | None = None,
    n_points: int | None = None,
    knot_subdivisions: int = KNOT_SUBDIVISIONS,
) -> tuple[list[float], list[float], float]:
    """S_stress(f) = |H(f)|**2 * S_wave(f), on the wave grid plus the RAO points.

    The grid defaults to the qualified response grid (RESPONSE_FREQ_MAX,
    RESPONSE_N_POINTS). For an RAO that is not constant, its knots inside the
    wave band and ``knot_subdivisions - 1`` evenly spaced points in each RAO
    interval (``_rao_points``) are added to it, so a resonance or plateau
    narrower than the wave spacing is integrated rather than stepped over. S_wave at an added point is the spectrum itself
    (the generator's closed-form shape, ``_shape_capturing_spectra``), scaled by the
    factor that renormalises the wave grid to Hs; Hs is therefore set on the
    wave grid, and the trapezoidal
    wave m0 on the merged grid can differ from Hs**2/16 by the wave grid's
    quadrature error. The router picks ``knot_subdivisions`` per sea state
    (``_resolved_subdivisions``) and checks the grid convergence.

    Accepted input domain: the router has already checked the RAO (finite,
    non-negative, strictly increasing frequencies; finite, non-negative gains)
    and S-N inputs; Hs and Tp are checked here as positive finite numbers and
    gamma as a finite number, all with ``digitalmodel.common.validate.finite``.
    ``knot_subdivisions`` is an internal positive integer.

    Follows ``parametric.generate._spectral_fatigue_annual_damage`` with the
    constant ``stress_gain_MPa_per_m`` replaced by the interpolated RAO H(f).
    That caller keeps the legacy 2.0 rad/s truncation; this one uses the
    response grid (#4094).
    """
    import numpy as np
    from scipy.integrate import trapezoid

    from digitalmodel.hydrodynamics.wave_spectra import RESPONSE_FREQ_MAX, RESPONSE_N_POINTS

    kind = str(wave_spectrum.get("type", "jonswap")).strip().lower()
    if kind not in _SPECTRA:
        raise ValueError(
            f"{location_id} wave_spectrum.type must be one of {sorted(_SPECTRA)}; got {kind!r}"
        )
    hs = _positive(wave_spectrum, "Hs", f"{location_id} wave_spectrum.Hs")
    tp = _positive(wave_spectrum, "Tp", f"{location_id} wave_spectrum.Tp")

    spectra = _shape_capturing_spectra()
    # Qualified response grid (#4094, PRO-93): converged to 1 % for Tp 3-20 s.
    grid = {"freq_max": RESPONSE_FREQ_MAX if freq_max is None else freq_max,
            "n_points": RESPONSE_N_POINTS if n_points is None else n_points}
    if kind == "jonswap":
        gamma = _number(wave_spectrum.get("gamma", 3.3), f"{location_id} wave_spectrum.gamma")
        omega, s_omega = spectra.jonswap(hs=hs, tp=tp, gamma=gamma, **grid)
    elif kind == "pierson_moskowitz":
        omega, s_omega = spectra.pierson_moskowitz(hs=hs, tp=tp, **grid)
    else:
        omega, s_omega = spectra.bretschneider(hs=hs, tp=tp, **grid)

    f_hz = omega / (2.0 * np.pi)  # rad/s -> Hz
    s_wave_hz = s_omega * 2.0 * np.pi  # m^2*s (per rad/s) -> m^2/Hz

    # Resolve every RAO interval inside the wave band (#8919 review point 1).
    added = _rao_points(rao_freq, rao_stress, knot_subdivisions)
    added = added[(added > f_hz[0]) & (added < f_hz[-1])]
    merged = np.union1d(f_hz, added)
    if merged.size > f_hz.size:
        # Evaluate the spectrum itself at the added points, with the factor that
        # renormalises the wave grid to Hs. Linear interpolation of S_wave
        # misses the curvature of a sharp spectrum under a narrow RAO peak
        # (#8919 review round 3, point 1).
        raw = spectra.raw_shape
        if raw is None:
            raise RuntimeError("the wave spectrum generator did not report its shape")
        # The factor WaveSpectra._normalize_to_significant_height applies on the grid.
        factor = (hs**2 / 16.0) / spectra.spectral_moment(omega, raw(omega), n=0)
        s_wave_hz = raw(merged * 2.0 * np.pi) * factor * 2.0 * np.pi
    f_hz = merged

    lo = max(rao_freq[0], f_hz[0])
    hi = min(rao_freq[-1], f_hz[-1])
    if lo >= hi:
        raise ValueError(
            f"{location_id} RAO band [{rao_freq[0]:g}, {rao_freq[-1]:g}] Hz has no "
            f"positive-width overlap with wave grid [{f_hz[0]:g}, {f_hz[-1]:g}] Hz"
        )
    rao_interp = np.interp(f_hz, rao_freq, rao_stress)  # MPa/m, clamped to RAO ends
    stress_psd = (rao_interp**2) * s_wave_hz  # MPa^2/Hz
    variance = trapezoid(stress_psd, f_hz)
    if not math.isfinite(variance) or variance <= 0.0:
        raise ValueError(f"{location_id} stress variance must be positive and finite")

    # Split crossing trapezoids at the actual band edges on the same piecewise
    # linear PSD used for m0. Integrate the tails separately across the gap.
    below = np.append(f_hz[f_hz < lo], lo)
    above = np.insert(f_hz[f_hz > hi], 0, hi)
    tails = trapezoid(np.interp(below, f_hz, stress_psd), below)
    tails += trapezoid(np.interp(above, f_hz, stress_psd), above)
    # Separate trapezoidal sums can round the tails one ULP above the total.
    fraction = min(float(tails / variance), 1.0)
    return f_hz.tolist(), stress_psd.tolist(), fraction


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


def _rao_points(rao_freq: list[float], rao_stress: list[float], parts: int):
    """RAO knots and ``parts - 1`` evenly spaced interior points of every RAO interval.

    Every interval is subdivided, flat ones included: a flat plateau of a
    varying RAO can span the sharp part of the wave spectrum, and the wave grid
    alone under-resolves it (#8919 review round 4, point 1). A constant RAO adds
    no points and keeps the plain wave grid (the fixed-gain screening case).
    """
    import numpy as np

    f = np.asarray(rao_freq, dtype=float)
    h = np.asarray(rao_stress, dtype=float)
    if np.all(h == h[0]):
        return np.empty(0)
    steps = np.arange(1, parts) / parts
    interior = (f[:-1, None] + np.diff(f)[:, None] * steps).ravel()
    return np.union1d(f, interior)


GRID_TOLERANCE = 0.01  # maximum relative damage change for either refinement


def _damage_per_year(
    rao_freq: list[float],
    rao_stress: list[float],
    wave_spectrum: dict[str, Any],
    location_id: str,
    sn_slope: float,
    method: str,
    **grid: Any,
) -> float:
    """Annual damage on one response grid, for intercept log10(a) = 12.

    Only ratios of this damage are used, and the damage is proportional to 1/a.
    """
    import numpy as np

    from digitalmodel.fatigue.spectral_fatigue import compute_spectral_moments
    from digitalmodel.spectral_fatigue.workflow import METHODS

    f_hz, psd, _ = _stress_psd_from_rao(rao_freq, rao_stress, wave_spectrum, location_id, **grid)
    moments = compute_spectral_moments(np.asarray(f_hz), np.asarray(psd))
    return METHODS[method](moments, sn_slope=sn_slope, sn_intercept=12.0).damage_per_year


def _resolved_subdivisions(
    rao_freq: list[float],
    rao_stress: list[float],
    wave_spectrum: dict[str, Any],
    location_id: str,
    sn_slope: float,
    method: str = "dirlik",
) -> tuple[int, float]:
    """Subdivisions per RAO interval at which the damage is resolved, and its last change.

    Starting at KNOT_SUBDIVISIONS, the subdivisions are doubled on the fixed
    wave grid (so the Hs normalisation does not move) until two successive
    levels differ by less than RESOLUTION_TOLERANCE, or MAX_KNOT_SUBDIVISIONS is
    reached. The finer level is returned. A single comparison of two coarse
    levels can agree while both are wrong: for a 25 MPa/m resonance on a
    gamma-7 JONSWAP, 16 subdivisions gave a life 1.70 % above quadrature
    while halving the spacing changed it by only 0.79 % (#8919 review round 5).
    The router adds the last change to the grid changes, so an unresolved RAO is
    not qualified.
    """
    parts = KNOT_SUBDIVISIONS
    previous = _damage_per_year(rao_freq, rao_stress, wave_spectrum, location_id,
                                sn_slope, method, knot_subdivisions=parts)
    while True:
        damage = _damage_per_year(rao_freq, rao_stress, wave_spectrum, location_id,
                                  sn_slope, method, knot_subdivisions=2 * parts)
        change = abs(damage / previous - 1.0)
        parts *= 2
        if change < RESOLUTION_TOLERANCE or parts >= MAX_KNOT_SUBDIVISIONS:
            return parts, change
        previous = damage


GRID_TOLERANCE = 0.01  # maximum relative damage change for either refinement


def _grid_doubling_change(
    rao_freq: list[float],
    rao_stress: list[float],
    wave_spectrum: dict[str, Any],
    location_id: str,
    sn_slope: float,
    method: str = "dirlik",
    knot_subdivisions: int = KNOT_SUBDIVISIONS,
) -> float:
    """Larger damage change from halving spacing or doubling cutoff independently.

    Halving the spacing halves both the wave spacing and the RAO interval
    sampling (``knot_subdivisions``, the resolved level from
    ``_resolved_subdivisions`` in the router), so a wave grid too coarse for
    the Hs normalisation shows as a change and refuses qualification.

    The RAO is continued at its endpoint value above its band. If that value is
    not small, the stress PSD keeps the omega**-5 wave tail and the damage grows
    with the cutoff (about 2 % per doubling for a constant RAO), so no grid is
    qualified. A constant stress gain at high frequency is not physical; a stress
    RAO that rolls off within its band converges on the response grid.
    """
    from digitalmodel.hydrodynamics.wave_spectra import RESPONSE_FREQ_MAX, RESPONSE_N_POINTS

    # The first point is 0.02 rad/s. Halve the wave spacing and the RAO
    # interval sampling at fixed cutoff, then double the cutoff at the
    # original spacing and sampling.
    n, k = RESPONSE_N_POINTS, knot_subdivisions
    damage = [
        _damage_per_year(rao_freq, rao_stress, wave_spectrum, location_id, sn_slope, method,
                         freq_max=RESPONSE_FREQ_MAX * cutoff, n_points=points,
                         knot_subdivisions=parts)
        for cutoff, points, parts in ((1, n, k), (1, 2 * n - 1, 2 * k), (2, 2 * n, k))
    ]
    return max(abs(d / damage[0] - 1.0) for d in damage[1:])


def _stress_rao(
    location: dict[str, Any], location_id: str
) -> tuple[list[float], list[float]]:
    freq = location.get("rao_frequency_Hz")
    stress = location.get("rao_stress_MPa_per_m")
    if not isinstance(freq, list) or not isinstance(stress, list):
        raise ValueError(
            f"{location_id} needs list rao_frequency_Hz and rao_stress_MPa_per_m"
        )
    if len(freq) != len(stress) or len(freq) < 2:
        raise ValueError(
            f"{location_id} rao_frequency_Hz and rao_stress_MPa_per_m must be equal-length (>=2)"
        )
    freq = [_number(v, f"{location_id} rao_frequency_Hz") for v in freq]
    stress = [_number(v, f"{location_id} rao_stress_MPa_per_m") for v in stress]
    if any(v < 0 for v in freq):
        raise ValueError(f"{location_id} rao_frequency_Hz must be non-negative")
    if any(b <= a for a, b in zip(freq, freq[1:])):
        raise ValueError(f"{location_id} rao_frequency_Hz must be strictly increasing")
    if any(v < 0.0 for v in stress):
        raise ValueError(f"{location_id} rao_stress_MPa_per_m must be non-negative")
    return freq, stress


def _method_name(settings: dict[str, Any]) -> str:
    """The damage estimator the report uses, so the grid check matches it."""
    from digitalmodel.spectral_fatigue.workflow import METHODS

    name = str(settings.get("method", "dirlik")).strip().lower()
    if name not in METHODS:
        raise ValueError(
            f"rao_spectral_fatigue method must be one of {sorted(METHODS)}; got {name!r}"
        )
    return name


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
