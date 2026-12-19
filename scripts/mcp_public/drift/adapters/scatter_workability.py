import numpy as np
from digitalmodel.marine_ops.installation.models import OperabilityResult
from digitalmodel.marine_ops.installation.operability import weather_window_operability


def run(a):
    lim = a["limits"]
    if isinstance(lim, (int, float)):
        op = OperabilityResult(float(lim), np.array([]), "", 0.0, {})
    elif isinstance(lim, list):
        op = OperabilityResult(
            0.0, np.array(lim, float), "", 0.0, {"tp_range_s": np.array(a["Tp"], float)}
        )
    else:
        op = OperabilityResult(
            0.0,
            np.array(lim["Hs"], float),
            "",
            0.0,
            {"tp_range_s": np.array(lim["Tp"], float)},
        )
    pct = weather_window_operability(
        op,
        np.array(a["Hs"], float),
        np.array(a["Tp"], float),
        np.array(a["counts"], float),
    )
    return {"operability_pct": pct}
