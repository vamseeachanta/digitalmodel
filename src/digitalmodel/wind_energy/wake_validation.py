"""Wake model check against measured row power at a farm not used for tuning.

The direction spread of 5 deg used by :func:`.wake.farm_table` was chosen to
match the Horns Rev 1 row (see the Horns Rev test), so that comparison is a
calibration. This module compares the same models, with the same constants,
against measured row power at Lillgrund (48 Siemens SWT-2.3-93 turbines,
Sweden): free stream 9 +/- 0.5 m/s, four directions, two rows each.

Measured data, layout and turbine table: the open-source PyWake package
(DTU Wind Energy, MIT licence), wheel ``py_wake-2.6.5``, files
``py_wake/validation/data/Lillgrund_WFdata_wd*_Row*.dat`` and
``py_wake/validation/lillgrund.py``. The measured values are tabulated in
those files, not read off a figure. Details in ``data/SOURCES.md``.

The comparison follows the Horns Rev test: the direction bin of +/- 2.5 deg
convolved with the Gaussian direction spread, turbine power averaged over the
directions, each row normalised by its first turbine. The error counts every
measured turbine after the first (the first is 1 by definition).
"""

from __future__ import annotations

import csv
from dataclasses import dataclass

import numpy as np

from .power_curve import DATA_DIR, PowerCurve
from .wake import DEFAULT_K, Layout, direction_weights, turbine_speeds
from digitalmodel.common import validate as _v

#: Model constants as tuned for the reference case (case file ``farm.wake_k``,
#: ``farm.direction_sigma_deg``); none is refitted here.
TUNED_K = {"gaussian": 0.027, "jensen": DEFAULT_K["jensen"]}
TUNED_SIGMA_DEG = 5.0
BIN_HALF_WIDTH_DEG = 2.5
LILLGRUND_SPEED_MS = 9.0


@dataclass
class RowMeasurement:
    """Measured power ratio along one row for one direction."""

    direction_deg: float
    row: str
    turbines: np.ndarray  # layout index, first turbine first
    power_ratio: np.ndarray  # P_i / P_1
    standard_error: np.ndarray  # (std / P_1) / sqrt(samples)


def _rows(name: str) -> list[dict]:
    return list(csv.DictReader((DATA_DIR / name).read_text(encoding="utf-8").splitlines()))


def lillgrund_layout() -> Layout:
    """Turbine positions (UTM easting and northing, metres)."""
    r = _rows("lillgrund_layout.csv")
    return Layout(np.array([float(x["x_m"]) for x in r]), np.array([float(x["y_m"]) for x in r]))


def lillgrund_turbine() -> PowerCurve:
    """Siemens SWT-2.3-93 power and thrust table as packaged in PyWake (92.6 m rotor, 65 m hub)."""
    return PowerCurve.from_csv(DATA_DIR / "swt23_93_power_ct.csv", 92.6, 65.0, name="SWT-2.3-93")


def lillgrund_rows() -> list[RowMeasurement]:
    """The eight measured row cases, in file order."""
    out: dict[tuple, list] = {}
    for r in _rows("lillgrund_row_power.csv"):
        out.setdefault((float(r["direction_deg"]), r["row"]), []).append(r)
    cases = []
    for (wd, row), rs in out.items():
        rs.sort(key=lambda x: int(x["position"]))
        n = np.array([float(x["samples"]) for x in rs])
        cases.append(RowMeasurement(
            wd, row, np.array([int(x["turbine"]) for x in rs]),
            np.array([float(x["power_ratio"]) for x in rs]),
            np.array([float(x["power_std_ratio"]) for x in rs]) / np.sqrt(n)))
    return cases


def binned_turbine_power(layout: Layout, curve: PowerCurve, direction_deg: float, speed_ms: float,
                         model: str, k: float, sigma_deg: float = TUNED_SIGMA_DEG,
                         half_width_deg: float = BIN_HALF_WIDTH_DEG) -> np.ndarray:
    """Turbine power, kW, averaged over the direction bin and the direction spread."""
    off, w = direction_weights(sigma_deg, half_width_deg)
    p = np.zeros(layout.n)
    for o, wi in zip(off, w):
        p += wi * curve.power(turbine_speeds(layout, curve, direction_deg + o, [speed_ms], model, k)[0])
    return p


def lillgrund_errors(model: str, k: float | None = None, sigma_deg: float = TUNED_SIGMA_DEG) -> dict:
    """Model minus measured power ratio for every case; RMS and mean error.

    ``k`` defaults to the tuned value of the model.
    """
    _v.non_negative("sigma_deg", sigma_deg)
    k = TUNED_K[model] if k is None else k
    lay, curve = lillgrund_layout(), lillgrund_turbine()
    cases, all_err = [], []
    for c in lillgrund_rows():
        p = binned_turbine_power(lay, curve, c.direction_deg, LILLGRUND_SPEED_MS, model, k, sigma_deg)
        ratio = p[c.turbines] / p[c.turbines[0]]
        err = (ratio - c.power_ratio)[1:]
        all_err.append(err)
        cases.append({"direction_deg": c.direction_deg, "row": c.row,
                      "model_ratio": ratio, "measured_ratio": c.power_ratio,
                      "standard_error": c.standard_error,
                      "rms": float(np.sqrt(np.mean(err**2))), "mean_error": float(err.mean())})
    e = np.concatenate(all_err)
    return {"model": model, "k": k, "sigma_deg": sigma_deg, "points": int(e.size),
            "rms": float(np.sqrt(np.mean(e**2))), "mean_error": float(e.mean()), "cases": cases}


def sigma_sensitivity(model: str, sigmas=np.arange(0.0, 10.01, 0.5), k: float | None = None) -> list[tuple]:
    """RMS error against the direction spread, other constants as tuned.

    A sensitivity only: the reference case keeps 5 deg.
    """
    return [(float(s), lillgrund_errors(model, k, float(s))["rms"]) for s in sigmas]
