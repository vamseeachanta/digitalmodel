"""Worked examples of src/digitalmodel/solvers/orcaflex/results_analysis/docs/regression-uncertainty.md, run on the current code (#5416)."""

import numpy as np
from digitalmodel.solvers.orcaflex.results_analysis.statistical_analysis import (
    StatisticalAnalysisService,
)

DOCUMENT = (
    "src/digitalmodel/solvers/orcaflex/results_analysis/docs/regression-uncertainty.md"
)


def cases():
    x = np.array([1.0, 2.0, 3.0, 4.0, 5.0])
    y = np.array([2.0, 4.0, 5.0, 4.0, 5.0])
    r = StatisticalAnalysisService().perform_linear_regression(
        x, y, confidence_level=0.95
    )
    ci = r.confidence_intervals
    print(ci)
    out = [
        {"label": "slope", "stated": 0.6, "computed": r.slope, "tolerance": 0.05},
        {
            "label": "intercept",
            "stated": 2.2,
            "computed": r.intercept,
            "tolerance": 0.05,
        },
        {
            "label": "residual sd",
            "stated": 0.9,
            "computed": r.std_error,
            "tolerance": 0.05,
        },
        {
            "label": "p-value %",
            "stated": 12.4,
            "computed": r.p_value * 100,
            "tolerance": 0.05,
        },
    ]
    names = list(ci)
    sl = ci.get("slope")
    ic = ci.get("intercept")
    out += [
        {"label": "slope CI lo", "stated": -0.3, "computed": sl[0], "tolerance": 0.05},
        {"label": "slope CI hi", "stated": 1.5, "computed": sl[1], "tolerance": 0.05},
        {
            "label": "intercept CI lo",
            "stated": -0.8,
            "computed": ic[0],
            "tolerance": 0.05,
        },
        {
            "label": "intercept CI hi",
            "stated": 5.2,
            "computed": ic[1],
            "tolerance": 0.05,
        },
    ]
    r2 = StatisticalAnalysisService().perform_linear_regression(
        np.tile(x, 10), np.tile(y, 10), confidence_level=0.95
    )
    out += [
        {"label": "x10 slope", "stated": 0.6, "computed": r2.slope, "tolerance": 1e-9},
        {
            "label": "x10 s=sqrt(1/2)",
            "stated": 0.5**0.5,
            "computed": r2.std_error,
            "tolerance": 1e-9,
        },
    ]
    return out
