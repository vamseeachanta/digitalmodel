#!/usr/bin/env python3
"""Grid convergence of the three response callers of #4094 (job PRO-93).

For each caller and peak period Tp = 3 to 20 s, the result is computed on the
legacy grid (2.0 rad/s, 100 points) and on grids whose cutoff and point count
are doubled together, starting at the legacy grid. A grid is converged when
doubling both changes the result by less than --tolerance (default 1 %).
The results are ratios, so Hs (4 m) does not change them.

    uv run python scripts/studies/response_grid_convergence.py --output report.json

Writes nothing unless --output is given.
"""

from __future__ import annotations

import argparse
import json
import math
from contextlib import contextmanager
from pathlib import Path
from unittest import mock

import numpy as np

HS = 4.0
TPS = [3.0, 4.0, 5.0, 6.0, 8.0, 10.0, 12.0, 15.0, 20.0]
CUTOFFS = [2.0, 4.0, 8.0, 16.0, 32.0, 64.0]  # rad/s; points double with them
BASE_POINTS = 100


@contextmanager
def grid(freq_max: float, n_points: int):
    """Run a caller with its grid constants replaced by this grid."""
    from digitalmodel.hydrodynamics import wave_spectra
    from digitalmodel.hydrodynamics.hull_library import catalog

    # The fixed-gain caller reads LEGACY_* and the RAO caller RESPONSE_* from
    # wave_spectra at call time; the catalog binds RESPONSE_* at import.
    with mock.patch.object(wave_spectra, "LEGACY_FREQ_MAX", freq_max), \
            mock.patch.object(wave_spectra, "LEGACY_N_POINTS", n_points), \
            mock.patch.object(wave_spectra, "RESPONSE_FREQ_MAX", freq_max), \
            mock.patch.object(wave_spectra, "RESPONSE_N_POINTS", n_points), \
            mock.patch.object(catalog, "RESPONSE_FREQ_MAX", freq_max), \
            mock.patch.object(catalog, "RESPONSE_N_POINTS", n_points):
        yield


def parametric(tp: float) -> float:
    """Annual Dirlik damage, constant gain 20 MPa/m (atlas response kwargs)."""
    from digitalmodel.parametric.generate import _spectral_fatigue_annual_damage

    return _spectral_fatigue_annual_damage({"Hs": HS, "Tp": tp})


RAO_F = [0.04, 0.06, 0.08, 0.10, 0.12, 0.16, 0.24, 0.40]  # Hz, example location
RAO_S = [1.2, 3.3, 7.4, 9.0, 6.7, 2.9, 0.8, 0.2]  # MPa/m


def rao_fatigue(tp: float, continuation: str = "constant_endpoint") -> float:
    """Annual Dirlik damage with the example riser-splash-zone stress RAO."""
    from digitalmodel.fatigue.spectral_fatigue import compute_spectral_moments, dirlik_damage
    from digitalmodel.rao_spectral_fatigue.workflow import _stress_psd_from_rao

    f, psd, _ = _stress_psd_from_rao(
        RAO_F, RAO_S, {"type": "jonswap", "Hs": HS, "Tp": tp, "gamma": 3.3}, "study"
    )
    f, psd = np.asarray(f), np.asarray(psd)
    if continuation == "zero":
        psd = np.where(f <= RAO_F[-1], psd, 0.0)
    moments = compute_spectral_moments(f, psd)
    return dirlik_damage(moments, sn_slope=3.0, sn_intercept=12.164).damage_per_year


def catalog(tp: float, rao_top: float = 2.0) -> float:
    """Significant heave (m) for a unit heave RAO on 0.1 rad/s to rao_top."""
    from digitalmodel.hydrodynamics.hull_library.catalog import (
        HullCatalog,
        SeaStateDefinition,
    )
    from digitalmodel.hydrodynamics.models import RAOData

    freq = np.linspace(0.1, rao_top, 20)
    amplitudes = np.ones((20, 1, 6)) * 0.5
    amplitudes[:, :, 2] = 1.0
    rao = RAOData(frequencies=freq, directions=np.array([0.0]), amplitudes=amplitudes,
                  phases=np.zeros((20, 1, 6)), vessel_name="study")
    profiles = Path(__file__).resolve().parents[2] / "data/hull_library/profiles"
    response = HullCatalog(profiles_dir=profiles).compute_motions(
        "unit_box", SeaStateDefinition(significant_height=HS, peak_period=tp), rao,
        max_uncovered_m0_fraction=1.0,
    )
    return float(response.significant_values["heave_sig"])


def sweep(caller, **kwargs):
    rows = []
    for tp in TPS:
        values = []
        for cutoff in CUTOFFS:
            n = int(BASE_POINTS * cutoff / CUTOFFS[0])
            with grid(cutoff, n):
                try:
                    values.append(caller(tp, **kwargs))
                except ValueError as exc:
                    values.append(f"refused: {exc}"[:120])
        numeric = [v for v in values if isinstance(v, float)]
        steps = [abs(b / a - 1.0) if isinstance(a, float) and isinstance(b, float) and a
                 else None for a, b in zip(values, values[1:])]
        converged = next((CUTOFFS[i] for i, s in enumerate(steps)
                          if s is not None and s < 0.01), None)
        rows.append({"Tp_s": tp, "values": values, "doubling_change": steps,
                     "first_converged_cutoff_rad_s": converged,
                     "legacy_vs_finest": (numeric[0] / numeric[-1] - 1.0)
                     if len(numeric) == len(values) else None})
    return rows


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    report = {
        "Hs_m": HS, "cutoffs_rad_s": CUTOFFS,
        "points": [int(BASE_POINTS * c / CUTOFFS[0]) for c in CUTOFFS],
        "parametric_constant_gain": sweep(parametric),
        "rao_fatigue_constant_endpoint": sweep(rao_fatigue),
        "rao_fatigue_zero_beyond_rao": sweep(rao_fatigue, continuation="zero"),
        "catalog_heave_rao_to_2_rad_s": sweep(catalog),
        "catalog_heave_rao_to_4_rad_s": sweep(catalog, rao_top=4.0),
    }
    text = json.dumps(report, indent=1, default=lambda v: None if isinstance(v, float)
                      and not math.isfinite(v) else v)
    if args.output:
        args.output.write_text(text + "\n", encoding="utf-8")
    for name, rows in report.items():
        if isinstance(rows, list) and rows and isinstance(rows[0], dict):
            print(name)
            for row in rows:
                steps = ["-" if s is None else f"{100 * s:.2f}%" for s in row["doubling_change"]]
                first = row["values"][0]
                print(f"  Tp {row['Tp_s']:5.1f}  legacy {first if isinstance(first, str) else f'{first:.6g}'}"
                      f"  doubling: {' '.join(steps)}  converged at {row['first_converged_cutoff_rad_s']}")


if __name__ == "__main__":
    main()
