"""RED-PROOF STUB (#5909): a gate that accepts every input without computing anything.

This is the broken behaviour the gate exists to stop. The tests must fail against it.
"""

from __future__ import annotations

STRONG_BASELINE = "full solver at the same point"


class OutOfTrainingRange(ValueError):
    pass


class OutOfTrainingRangeWarning(UserWarning):
    pass


def balance_check(case_type, inflow, outflow, recorded_pct=None, limits=None):
    return {"status": "pass", "imbalance_pct": recorded_pct, "limit_pct": None, "limit_source": "", "reason": ""}


def representative_size(cells, extent, dims=3):
    return 1.0


def grid_check(h, f, formal_order=2.0, fs=1.25):
    return {"status": "pass", "observed_order": None, "gci_fine_pct": None, "gci_fine_capped_pct": None,
            "extrapolated": None, "u_num": None, "warnings": [], "reason": ""}


def validation_check(S, D, u_num, u_input, u_D, k=2.0, required_abs=None):
    return {"status": "pass", "E": S - D, "u_val": 0.0, "model_error_interval": [S - D, S - D],
            "model_error_resolved": False, "E_pct_of_D": 0.0, "reason": ""}


class RangeGuard:
    def __init__(self, name, ranges, mode="refuse"):
        self.name, self.ranges, self.mode = name, ranges, mode

    @classmethod
    def from_training(cls, name, samples, inputs, mode="refuse"):
        return cls(name, {}, mode)

    def check(self, query):
        return {"status": "pass", "outside": {}}

    def require(self, query):
        return self.check(query)


def baseline_check(value, solver_value, tolerance_pct, baseline_kind):
    return {"status": "pass", "error_pct": 0.0, "reason": ""}


def gate(case_id, case_type, runs, grid=None, validation=None, surrogate=None, formal_order=2.0):
    return {"case": case_id, "verdict": "accepted", "reasons": [],
            "checks": {k: {"status": "pass", "runs": [], "quantities": {}}
                       for k in ("balance", "grid", "validation", "range_guard")}}
