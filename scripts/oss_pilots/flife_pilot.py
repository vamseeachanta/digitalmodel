# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Optional pilot that runs FLife (MIT) beside digitalmodel.fatigue.spectral_fatigue
# ABOUTME: on two pinned stress PSDs. Cross-check only; not used in production numbers.
"""FLife pilot: spectral fatigue damage against the in-house methods.

FLife (https://github.com/ladisk/FLife, MIT licence, PyPI ``FLife``) is an
optional cross-check. It is not a dependency of digitalmodel. Install it into
the test environment only:

    uv run --no-project --python 3.12 --no-sources \
        --with 'assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' \
        --with 'wkhtmltopdf==0.2' --with-editable '.[test]' --with FLife==3.0.1 \
        python scripts/oss_pilots/flife_pilot.py

Conventions compared:

* ``digitalmodel.fatigue.spectral_fatigue`` uses a range-based S-N curve,
  N = a / S**m with S the stress range (MPa). FLife's ``get_life(C, k)`` uses
  an amplitude-based curve, N = C / s_a**k. With S = 2 s_a the two curves are
  the same when C = a / 2**m; the adapter converts once in
  :func:`amplitude_intercept`.
* Both libraries use angular-frequency spectral moments
  m_n = integral (2 pi f)**n G(f) df of a one-sided PSD G(f) in MPa**2/Hz.
* FLife returns a life in seconds; damage rate = 1 / life (1/s).

Reference values. The time-domain reference synthesises a stationary Gaussian
history from the PSD (random phases, seeded) and counts it with
``digitalmodel.fatigue.rainflow_count``. It is a Monte Carlo estimate with a
sampling spread reported over the seeds, not an exact value.

S-N curve: DNV-RP-C203 (2011) Table 2-1, class D in air, first segment
(m = 3, log10 a = 12.164) applied as a single-slope curve over all ranges, as
the spectral closed forms assume. Values are read from
``digitalmodel.fatigue.c203_sn_tables``.

Units: MPa, Hz, seconds.
"""

from __future__ import annotations

import json
import math
import sys
import time
from dataclasses import asdict, dataclass

import numpy as np

from digitalmodel.fatigue import c203_sn_tables as c203
from digitalmodel.fatigue.rainflow import rainflow_count
from digitalmodel.fatigue.spectral_fatigue import (
    benasciutti_tovo_damage,
    compute_spectral_moments,
    dirlik_damage,
    narrow_band_damage,
    wirsching_light_damage,
)

FLIFE_VERSION_TESTED = "3.0.1"
_trapezoid = getattr(np, "trapezoid", None) or np.trapz
DETAIL = "D"
DF_HZ = 0.0005
F_MAX_HZ = 2.0


def _flife():
    import FLife  # optional; ImportError reaches the caller

    return FLife


def _installed_version() -> str | None:
    """Installed FLife distribution version, or None when it is absent."""
    from importlib import metadata

    try:
        return metadata.version("FLife")
    except metadata.PackageNotFoundError:
        return None


def flife_versions() -> dict[str, str | None]:
    """Version the pinned numbers were produced with, and the one installed."""
    return {"tested": FLIFE_VERSION_TESTED, "installed": _installed_version()}


def sn_curve(detail: str = DETAIL) -> tuple[float, float]:
    """Return (m, log10 a) of the C203 (2011) Table 2-1 first segment in air."""
    row = c203.BILINEAR[detail]
    return float(row.m1), float(row.log_a1_air)


def amplitude_intercept(m: float, log_a: float) -> float:
    """FLife amplitude intercept C for a range-based curve N = a / S**m."""
    return 10.0**log_a / 2.0**m


def frequency_axis() -> np.ndarray:
    return np.arange(0.0, F_MAX_HZ + DF_HZ / 2, DF_HZ)


def _band(f: np.ndarray, f_lo: float, f_hi: float, variance: float) -> np.ndarray:
    g = np.where((f >= f_lo) & (f <= f_hi), 1.0, 0.0)
    return variance * g / _trapezoid(g, f)


def psd_cases() -> dict[str, np.ndarray]:
    """Two pinned one-sided stress PSDs (MPa**2/Hz) on :func:`frequency_axis`.

    * ``narrow``: one band, 0.15 to 0.17 Hz, variance 400 MPa**2 (sigma 20 MPa),
      a wave-frequency response.
    * ``bimodal``: wave band 0.08 to 0.14 Hz, variance 300 MPa**2, plus a
      structural-mode band 0.90 to 1.10 Hz, variance 100 MPa**2; the shape of
      a riser or jumper stress response with a resonant mode.
    """
    f = frequency_axis()
    return {
        "narrow": _band(f, 0.15, 0.17, 400.0),
        "bimodal": _band(f, 0.08, 0.14, 300.0) + _band(f, 0.90, 1.10, 100.0),
    }


#: Gap between the modes, Hz, for two-band methods; None for one-band cases.
SPLIT_HZ = {"narrow": None, "bimodal": 0.5}
SEEDS = tuple(range(1, 21))


def in_house_rates(f, psd, m, log_a) -> dict[str, float]:
    mom = compute_spectral_moments(f, psd)
    return {
        "narrow_band": narrow_band_damage(mom, m, log_a).damage_rate,
        "wirsching_light": wirsching_light_damage(mom, m, log_a).damage_rate,
        "dirlik": dirlik_damage(mom, m, log_a).damage_rate,
        "benasciutti_tovo": benasciutti_tovo_damage(mom, m, log_a).damage_rate,
    }


def flife_rates(f, psd, m, log_a, split_hz: float | None = None) -> dict[str, float]:
    """FLife damage rates (1/s). Two-band methods run only when ``split_hz``
    names the gap between the modes; FLife's default ``equalAreaBands`` split
    is reported separately because it cuts at the median of the variance, not
    at the modal gap."""
    fl = _flife()
    sd = fl.SpectralData(input={"PSD": np.asarray(psd), "f": np.asarray(f)})
    c = amplitude_intercept(m, log_a)
    out = {
        "narrow_band": 1.0 / fl.Narrowband(sd).get_life(c, m),
        "wirsching_light": 1.0 / fl.WirschingLight(sd).get_life(c, m),
        "dirlik": 1.0 / fl.Dirlik(sd).get_life(c, m),
        "benasciutti_tovo": 1.0 / fl.TovoBenasciutti(sd).get_life(c, m, method="method 2"),
        # Methods with no in-house counterpart (FLife only).
        "zhao_baker": 1.0 / fl.ZhaoBaker(sd).get_life(c, m),
        "alpha075": 1.0 / fl.Alpha075(sd).get_life(c, m),
    }
    if split_hz is not None:
        bands = ("userDefinedBands", [split_hz, float(f[-1])])
        out["jiao_moan"] = 1.0 / fl.JiaoMoan(sd, PSD_splitting=bands).get_life(c, m)
        out["lotsberg"] = 1.0 / fl.Lotsberg(sd, PSD_splitting=bands).get_life(c, m)
        out["jiao_moan_default_split"] = 1.0 / fl.JiaoMoan(sd).get_life(c, m)
        out["lotsberg_default_split"] = 1.0 / fl.Lotsberg(sd).get_life(c, m)
    return out


def synthesise(f, psd, duration_s: float, fs_hz: float, seed: int) -> np.ndarray:
    """Stationary Gaussian history with one-sided PSD ``psd`` (random phase)."""
    rng = np.random.default_rng(seed)
    t = np.arange(0.0, duration_s, 1.0 / fs_hz)
    amp = np.sqrt(2.0 * psd * DF_HZ)
    keep = amp > 0
    phase = rng.uniform(0.0, 2.0 * math.pi, keep.sum())
    x = np.zeros_like(t)
    for a, fk, ph in zip(amp[keep], f[keep], phase):
        x += a * np.cos(2.0 * math.pi * fk * t + ph)
    return x


def time_domain_rate(f, psd, m, log_a, seeds=SEEDS, duration_s=2000.0, fs_hz=20.0):
    """Mean and sample standard deviation of rainflow damage rate over seeds.

    Each history spans one period of the 0.0005 Hz frequency grid (2000 s),
    so the synthesised process is exactly periodic over the record.
    """
    rates = []
    for s in seeds:
        x = synthesise(f, psd, duration_s, fs_hz, s)
        cyc = rainflow_count(x)
        d = float((cyc["cycles"] * cyc["stress_range"] ** m).sum() / 10.0**log_a)
        rates.append(d / duration_s)
    r = np.asarray(rates)
    return float(r.mean()), float(r.std(ddof=1))


@dataclass
class Row:
    case: str
    method: str
    digitalmodel: float | None
    flife: float | None
    rel_diff: float | None
    flife_over_time_domain: float | None


def run() -> dict:
    m, log_a = sn_curve()
    f = frequency_axis()
    rows: list[Row] = []
    td: dict[str, dict[str, float]] = {}
    timing: dict[str, float] = {}
    for name, psd in psd_cases().items():
        t0 = time.perf_counter()
        ours = in_house_rates(f, psd, m, log_a)
        timing[f"{name}_digitalmodel_ms"] = 1e3 * (time.perf_counter() - t0)
        t0 = time.perf_counter()
        theirs = flife_rates(f, psd, m, log_a, SPLIT_HZ[name])
        timing[f"{name}_flife_ms"] = 1e3 * (time.perf_counter() - t0)
        mean, sd = time_domain_rate(f, psd, m, log_a)
        td[name] = {"mean": mean, "std": sd, "n_seeds": len(SEEDS)}
        for meth, val in theirs.items():
            o = ours.get(meth)
            rows.append(Row(
                case=name,
                method=meth,
                digitalmodel=o,
                flife=val,
                rel_diff=None if o is None else abs(val - o) / o,
                flife_over_time_domain=val / mean,
            ))
    return {
        "flife_version": flife_versions(),
        "sn_curve": {"detail": DETAIL, "m": m, "log_a": log_a},
        "time_domain": td,
        "rows": [asdict(r) for r in rows],
        "timing_ms": timing,
    }


def main() -> int:
    try:
        _flife()
    except ModuleNotFoundError as exc:
        # Skip only for an absent FLife package; a missing FLife dependency
        # or a broken import inside FLife is raised so it surfaces.
        if exc.name != "FLife":
            raise
        print("FLife is not installed; pilot skipped.", file=sys.stderr)
        return 0
    print(json.dumps(run(), indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
