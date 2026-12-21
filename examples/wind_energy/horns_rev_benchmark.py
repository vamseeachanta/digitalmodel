"""Horns Rev 1 row efficiency: measured against the two wake models.

Measured: UpWind WP8 final report, Riso-R-1765 (2011), Table 11, 270 deg
+/- 2.5 deg, 8 m/s, mean of rows 2 to 7. V80: 80 m rotor, Ct 0.806 at 8 m/s
(PyWake example data, MIT licence). Ten turbines per row at 560 m (7 D).

    python examples/wind_energy/horns_rev_benchmark.py [out.json]
"""

from __future__ import annotations

import json
import sys

import numpy as np

from digitalmodel.wind_energy.power_curve import PowerCurve
from digitalmodel.wind_energy.wake import direction_averaged_speeds, grid_layout

MEASURED = [1.008, 0.673, 0.667, 0.630, 0.615, 0.602, 0.590, 0.575, 0.563, 0.550]


def main(out: str | None = None) -> dict:
    v80 = PowerCurve(np.array([3.0, 4.0, 15.0, 25.0]), np.array([0.0, 1.0, 2000.0, 2000.0]),
                     np.full(4, 0.806), 80.0, 70.0)
    lay = grid_layout(1, 10, 560.0, 560.0)
    res = {"measured": MEASURED}
    for model, k in (("gaussian", 0.027), ("jensen", 0.04)):
        for sigma in (0.0, 5.0):
            u = direction_averaged_speeds(lay, v80, 270.0, [8.0], model, k, sigma_deg=sigma, half_width_deg=2.5)[0]
            p = (u / 8.0) ** 3
            res[f"{model}_sigma{sigma:g}"] = {
                "row": [round(float(x), 3) for x in p],
                "rms": round(float(np.sqrt(np.mean((p - np.array(MEASURED)) ** 2))), 3),
            }
    if out:
        with open(out, "w", encoding="utf-8") as fh:
            json.dump(res, fh, indent=1)
    return res


if __name__ == "__main__":
    print(json.dumps(main(sys.argv[1] if len(sys.argv) > 1 else None), indent=1))
