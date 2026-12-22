"""Run the linear-wave and Morison pile engine against closed-form literature vectors (#161).

The vectors in ``tests/fixtures/test_vectors/hydrodynamics/closed_form_linear_wave.yaml``
are the Dean and Dalrymple (1991) linear-wave relations (dispersion, particle velocity and
acceleration) and the analytic depth integrals of the Morison load on a vertical pile to
still water level, evaluated at chosen inputs. They were not taken from digitalmodel, so
each assertion compares the engine with an outside formula (comparator class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.wave_loads.loads import RHO_SEAWATER, morison_member_load
from digitalmodel.wave_loads.theory import G, AiryWave, wave_number

FIXTURE = (Path(__file__).resolve().parents[1]
           / "fixtures/test_vectors/hydrodynamics/closed_form_linear_wave.yaml")
VECTORS = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))["worked_examples"]


def _by_prefix(prefix: str) -> list[dict]:
    selected = [v for v in VECTORS if v["id"].startswith(prefix)]
    assert selected, f"no vectors with prefix {prefix}"
    return selected


def _close(actual: float, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    assert vector["tolerance_kind"] == "relative"
    assert math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0), (
        f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}")


DISPERSION = _by_prefix("deandalrymple1991_dispersion_")
KINEMATICS = _by_prefix("deandalrymple1991_kinematics_")
PILE = (_by_prefix("deandalrymple1991_pile_inertia_") + _by_prefix("deandalrymple1991_pile_drag_")
        + _by_prefix("deandalrymple1991_pile_combined_"))


def test_fixture_holds_ten_traceable_records():
    assert len(VECTORS) == 10
    assert len({v["id"] for v in VECTORS}) == 10
    assert len(DISPERSION) + len(KINEMATICS) + len(PILE) == 10
    for v in VECTORS:
        assert v["use_as_test"] is True
        assert v["source"] and v["source_version"] and v["source_section"]
        assert set(v["input_units"]) == set(v["inputs"])
        assert set(v["output_units"]) == set(v["outputs"])


def test_vectors_use_the_engine_constants():
    for v in VECTORS:
        assert v["inputs"]["g"] == G, "the vectors assume the engine's gravity"
        if "rho" in v["inputs"]:
            assert v["inputs"]["rho"] == RHO_SEAWATER


@pytest.mark.parametrize("vector", DISPERSION, ids=lambda v: v["id"])
def test_stored_dispersion_satisfies_the_relation(vector):
    """Check the stored values against the dispersion relation, independently of the engine."""
    i, o = vector["inputs"], vector["outputs"]
    sigma = 2.0 * math.pi / i["T"]
    assert math.isclose(i["g"] * o["k"] * math.tanh(o["k"] * i["d"]), sigma**2, rel_tol=1e-12)
    assert math.isclose(o["L"] * o["k"], 2.0 * math.pi, rel_tol=1e-12)
    assert math.isclose(o["c"], o["L"] / i["T"], rel_tol=1e-12)
    if o["k"] * i["d"] > 20.0:  # deep water: L = g T^2 / (2 pi)
        assert math.isclose(o["L"], i["g"] * i["T"] ** 2 / (2.0 * math.pi), rel_tol=1e-12)


@pytest.mark.parametrize("vector", DISPERSION, ids=lambda v: v["id"])
def test_engine_dispersion_matches_closed_form(vector):
    i = vector["inputs"]
    _close(wave_number(i["T"], i["d"]), vector, "k")
    wave = AiryWave(1.0, i["T"], i["d"], stretching="none")
    _close(wave.wavelength, vector, "L")
    _close(wave.celerity, vector, "c")


@pytest.mark.parametrize("vector", KINEMATICS, ids=lambda v: v["id"])
def test_engine_kinematics_match_closed_form(vector):
    i = vector["inputs"]
    wave = AiryWave(i["H"], i["T"], i["d"], stretching="none")
    u, _ = wave.kinematics(0.0, [0.0, -0.5 * i["d"]])
    _close(float(u[0]), vector, "u_swl")
    _close(float(u[1]), vector, "u_mid")
    _, dudt = wave.kinematics(0.5 * math.pi, [-0.5 * i["d"]])
    _close(float(dudt[0]), vector, "dudt_mid")


@pytest.mark.parametrize("vector", PILE, ids=lambda v: v["id"])
def test_stored_pile_maxima_follow_from_the_amplitudes(vector):
    """Check the stored maxima against the stored amplitudes, independently of the engine."""
    i, o = vector["inputs"], vector["outputs"]
    if "F_inertia_amp" in o:
        # F = rho Cm (pi D^2/4) sigma^2 (H/2) / k, so the k recovered from F satisfies the dispersion relation.
        sigma = 2.0 * math.pi / i["T"]
        k = i["rho"] * i["Cm"] * 0.25 * math.pi * i["D"] ** 2 * sigma**2 * 0.5 * i["H"] / o["F_inertia_amp"]
        assert math.isclose(i["g"] * k * math.tanh(k * i["d"]), sigma**2, rel_tol=1e-12)
    for f in ("F", "M"):
        a = o.get(f"{f}_drag_amp", 0.0)
        b = o.get(f"{f}_inertia_amp", 0.0)
        expected = a + b * b / (4.0 * a) if 0.0 < b < 2.0 * a else max(a, b)
        assert math.isclose(o[f"{f}_max"], expected, rel_tol=1e-12)


@pytest.mark.parametrize("vector", PILE, ids=lambda v: v["id"])
def test_engine_pile_loads_match_closed_form(vector):
    i = vector["inputs"]
    wave = AiryWave(i["H"], i["T"], i["d"], stretching="none")
    load = morison_member_load(wave, i["D"], i["Cd"], i["Cm"], rho=i["rho"])
    _close(load.base_shear, vector, "F_max")
    _close(load.overturning_moment, vector, "M_max")
