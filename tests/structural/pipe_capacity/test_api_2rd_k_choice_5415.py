"""API STD 2RD burst factor k: named by the input, else the lowest k (#5415, PRO-121)."""

import math

import pytest

from digitalmodel.structural.pipe_capacity.custom.PipeCapacity import PipeCapacity

CODE = "API STD 2RD-2013 Section 5"


def _cfg(k, k_basis=None):
    internal = {"Fd": 0.60, "k": k}
    if k_basis is not None:
        internal["k_basis"] = k_basis
    return {
        "basename": "pipe_capacity",
        "DesignFactors": {CODE: {"internal_pressure": internal}},
        "Design": [{"Load Condition": {"Outer_Pipe": "internal_pressure"},
                    "InternalPressure": {"Outer_Pipe": 5000.0},
                    "ExternalPressure": {"Outer_Pipe": 0.0}}],
        "Outer_Pipe": {"Material": {"SMYS": 65000.0, "SMUS": 77000.0},
                       "Geometry": {"Nominal_OD": 10.75}},
    }


def _burst(cfg):
    capacity = PipeCapacity(cfg)
    return capacity.evaluate_burst_pressure_API_STD_2RD("Outer_Pipe", CODE, 0, 0.5)


def _expected(k):
    return 0.60 * k * (65000.0 + 77000.0) * math.log(10.75 / (10.75 - 1.0))


def test_without_k_basis_the_lowest_k_governs_and_is_reported():
    # Main took the API 5L row (0.45) for every pipe.
    cfg = _cfg({"API 5L": 0.45, "API 5CT": 0.40, "ASME": 0.50})
    assert _burst(cfg) == pytest.approx(_expected(0.40), rel=1e-12)
    used = cfg["pipe_capacity"]["Outer_Pipe"]["internal_pressure"][CODE]["k_used"]
    assert used["k"] == 0.40 and used["row"] == "API 5CT"
    assert "lowest k governs" in used["basis"]


def test_k_basis_names_the_row():
    cfg = _cfg({"API 5L": 0.45, "API 5CT": 0.40}, k_basis="API 5L")
    assert _burst(cfg) == pytest.approx(_expected(0.45), rel=1e-12)
    assert cfg["pipe_capacity"]["Outer_Pipe"]["internal_pressure"][CODE]["k_used"]["row"] == "API 5L"


def test_unknown_k_basis_is_refused():
    with pytest.raises(ValueError, match="k_basis"):
        _burst(_cfg({"API 5L": 0.45}, k_basis="API 5B"))


@pytest.mark.parametrize("k,basis", [(True, None), ({"a": True}, "a"), ({"a": True, "b": 0.45}, None)])
def test_boolean_factor(k, basis):
    # validate.positive reports a wrong type (a boolean) as TypeError.
    with pytest.raises((TypeError, ValueError), match=r"\bk\b"):
        _burst(_cfg(k, basis))
