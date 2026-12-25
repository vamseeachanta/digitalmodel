# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Optional FLife cross-check of the in-house spectral fatigue methods.

This module does not replace any digitalmodel method. It runs
``spectral_fatigue.dirlik_damage`` and the optional FLife package (MIT,
https://github.com/ladisk/FLife) on the same one-sided stress PSD and reports:

- ``dirlik``: in-house and FLife Dirlik damage rates and their relative
  difference;
- ``jiao_moan``: the FLife Jiao-Moan two-band damage rate with the band split
  at ``split_hz``. digitalmodel has no two-band method, so this row is
  reference only.

The split frequency is a required input. FLife's default band split cuts at
the median of the variance, not at the gap between the modes; on the bimodal
case of digitalmodel #5934 it more than doubles the Jiao-Moan estimate.

Conventions:

- The in-house S-N curve is range based, N = a / S**m, with ``sn_intercept``
  = log10(a) and S the stress range in MPa. FLife's ``get_life(C, k)`` is
  amplitude based, N = C / s_a**k. With S = 2 s_a the curves are equal when
  C = a / 2**m.
- Both use angular-frequency spectral moments of the PSD in MPa**2/Hz on a
  frequency axis in Hz.
- FLife returns a life in seconds; the damage rate is 1 / life, in 1/s.

FLife is installed only with the ``flife`` extra (``digitalmodel[flife]``).
The numbers pinned in the tests were produced with FLife 3.0.1.
Evaluation: digitalmodel #5934 and ``scripts/oss_pilots/flife_pilot.py``.
"""

from __future__ import annotations

import math
from typing import Any

import numpy as np

from digitalmodel.fatigue.spectral_fatigue import (
    _MAX_LOG10_INTERCEPT,
    _is_real,
    compute_spectral_moments,
    dirlik_damage,
)

FLIFE_VERSION_TESTED = "3.0.1"
_trapezoid = getattr(np, "trapezoid", None) or np.trapz


def _backend():
    try:
        import FLife
    except ModuleNotFoundError as exc:
        # Only an absent FLife becomes the install hint; a broken FLife
        # (for example a missing dependency of its own) is raised as is.
        if exc.name != "FLife":
            raise
        raise ImportError(
            "Install digitalmodel[flife] for the FLife spectral fatigue cross-check"
        ) from exc
    return FLife


def flife_version() -> dict[str, str | None]:
    """FLife version the pinned numbers came from, and the one installed."""
    from importlib import metadata

    try:
        installed = metadata.version("FLife")
    except metadata.PackageNotFoundError:
        installed = None
    return {"tested": FLIFE_VERSION_TESTED, "installed": installed}


def amplitude_intercept(sn_slope: float, sn_intercept: float) -> float:
    """FLife amplitude intercept C = a / 2**m for a range curve N = a / S**m."""
    return 10.0 ** float(sn_intercept) / 2.0 ** float(sn_slope)


def _check_inputs(frequency, psd, sn_slope, sn_intercept, split_hz):
    try:
        f = np.asarray(frequency, dtype=float)
        s = np.asarray(psd, dtype=float)
    except (TypeError, ValueError) as exc:
        raise ValueError("frequency and psd must be numeric arrays") from exc
    if f.ndim != 1 or s.ndim != 1 or f.size != s.size or f.size < 3:
        raise ValueError(
            "frequency and psd must be one-dimensional, of equal length and at "
            f"least 3 points, got shapes {f.shape} and {s.shape}"
        )
    if not (np.all(np.isfinite(f)) and np.all(np.isfinite(s))):
        raise ValueError("frequency and psd must be finite")
    if f[0] < 0 or np.any(np.diff(f) <= 0):
        raise ValueError("frequency must be non-negative and strictly increasing, in Hz")
    if np.any(s < 0) or not np.any(s > 0):
        raise ValueError("psd must be non-negative with at least one positive value, in MPa**2/Hz")
    if not _is_real(sn_slope) or not math.isfinite(sn_slope) or sn_slope < 1.0:
        raise ValueError(f"sn_slope must be a finite number of at least 1, got {sn_slope!r}")
    if (
        not _is_real(sn_intercept)
        or not math.isfinite(sn_intercept)
        or sn_intercept > _MAX_LOG10_INTERCEPT
    ):
        raise ValueError(
            "sn_intercept is log10(a), not a: it must be finite and at most "
            f"{_MAX_LOG10_INTERCEPT:g}, got {sn_intercept!r}"
        )
    if not _is_real(split_hz) or not math.isfinite(split_hz) or not f[0] < split_hz < f[-1]:
        raise ValueError(
            f"split_hz must be a finite frequency between {f[0]:g} and {f[-1]:g} Hz, "
            f"the gap between the two modes, got {split_hz!r}"
        )
    low = s * (f <= split_hz)
    high = s * (f > split_hz)
    if not (_trapezoid(low, f) > 0 and _trapezoid(high, f) > 0):
        raise ValueError(
            f"split_hz {split_hz!r} leaves one band without variance; place it "
            "between the two modes"
        )
    return f, s


def crosscheck_spectral_fatigue(
    frequency,
    psd,
    sn_slope: float,
    sn_intercept: float,
    *,
    split_hz: float,
) -> list[dict[str, Any]]:
    """Damage rates of digitalmodel and FLife on the same stress PSD.

    Args:
        frequency: Frequency axis in Hz, non-negative and strictly increasing.
        psd: One-sided stress PSD in MPa**2/Hz on ``frequency``.
        sn_slope: S-N slope m of the range curve N = a / S**m.
        sn_intercept: log10(a) of the same curve, S in MPa.
        split_hz: Frequency in Hz between the two modes, for the two-band
            Jiao-Moan row. Both bands must carry variance.

    Returns:
        One row per method with keys ``method``, ``digitalmodel`` and
        ``flife`` (damage rate, 1/s), ``relative_difference``
        (``(digitalmodel - flife) / flife``; None for the reference-only row)
        and ``split_hz``.

    Raises:
        ValueError: An input is not usable; the message names it.
        ImportError: FLife is not installed (``digitalmodel[flife]``).
    """
    f, s = _check_inputs(frequency, psd, sn_slope, sn_intercept, split_hz)
    fl = _backend()
    m, log_a, split = float(sn_slope), float(sn_intercept), float(split_hz)
    ours = dirlik_damage(compute_spectral_moments(f, s), m, log_a).damage_rate
    data = fl.SpectralData(input={"PSD": s, "f": f})
    c = amplitude_intercept(m, log_a)
    dirlik = 1.0 / fl.Dirlik(data).get_life(c, m)
    bands = ("userDefinedBands", [split, float(f[-1])])
    jiao_moan = 1.0 / fl.JiaoMoan(data, PSD_splitting=bands).get_life(c, m)
    return [
        {
            "method": "dirlik",
            "digitalmodel": ours,
            "flife": dirlik,
            "relative_difference": (ours - dirlik) / dirlik,
            "split_hz": None,
        },
        {
            "method": "jiao_moan",
            "digitalmodel": None,
            "flife": jiao_moan,
            "relative_difference": None,
            "split_hz": split,
        },
    ]
