"""Closed-end Lamé, circular shaft torsion and synthetic coupon checks."""

import math

import pytest

from digitalmodel.structural.stress import stress_strain as ss
from digitalmodel.structural.stress.vm_stress import (
    LoadingCondition, MaterialProperties, PipeGeometry, PipeStressAnalyzer,
)
from digitalmodel.structural.stress.workflow import router


def pipe(wall=.02):
    return PipeStressAnalyzer(PipeGeometry(.2, wall), MaterialProperties(350e6, 500e6, 200e9, .3))


def test_torque():
    r = pipe().calculate_combined_stress(LoadingCondition(torque=150000))
    polar = math.pi * (.1**4 - .08**4) / 2
    assert r["von_mises"] == pytest.approx(math.sqrt(3) * 150000 * .1 / polar)
    assert r["safety_factor"] == pytest.approx(.832, abs=.0005)


def test_hydrostatic_shift():
    force = -245e6 * math.pi * (.1**2 - .08**2)
    r = pipe().calculate_combined_stress(LoadingCondition(35e6, 35e6, force))
    assert r["von_mises"] == pytest.approx(245e6)
    assert r["safety_factor"] == pytest.approx(233.1 / 245)


def test_bore():
    r = pipe(.005).calculate_combined_stress(LoadingCondition(13.3e6))
    assert r["von_mises"] == pytest.approx(math.sqrt(3) * 13.3e6 * 100**2 / (100**2 - 95**2))
    assert r["safety_factor"] < 1
    outer = pipe(.005).calculate_combined_stress(LoadingCondition(13.3e6), fibre=1)
    assert outer["von_mises"] == pytest.approx(math.sqrt(3) * 13.3e6 * 95**2 / (100**2 - 95**2))


def test_inverse_at_yield(monkeypatch):
    monkeypatch.setattr(ss, "HAS_SCIPY", False)
    model = ss.RambergOsgoodModel()
    assert model.calculate_stress(.00325, 200e9, 250e6, .002, 10) == pytest.approx(250e6)


CURVE = ss.StressStrainCurve([0, .001, .002, .004, .006, .008, .01],
                            [0, 200, 400, 420, 440, 460, 480])


def test_proof_stress():
    fit = ss.StressStrainAnalyzer().fit_ramberg_osgood(CURVE)
    assert fit["elastic_modulus"] == pytest.approx(200000)
    assert fit["yield_strength"] == pytest.approx(400 / (1 - 10000 / 200000))


def test_missing_optimizer(monkeypatch):
    monkeypatch.setattr(ss, "HAS_SCIPY", False)
    stress = [0, 10, 20, 30, 40, 320, 400, 480]
    data = ss.StressStrainCurve([s / 200000 + .002 * (s / 400)**5 for s in stress], stress)
    with pytest.raises(RuntimeError, match="SciPy"):
        ss.StressStrainAnalyzer().fit_ramberg_osgood(data)


def test_optimizer_failure(monkeypatch):
    from types import SimpleNamespace

    monkeypatch.setattr(ss, "least_squares", lambda *a, **kw: SimpleNamespace(success=False))
    with pytest.raises(RuntimeError, match="converge"):
        ss.StressStrainAnalyzer().fit_ramberg_osgood(CURVE)


def test_proportional_crossing():
    props = ss.StressStrainAnalyzer().calculate_engineering_properties(CURVE)
    assert props["proportional_limit"] == pytest.approx(380 / (1 - 1.01 / 20))


@pytest.mark.parametrize("key,value", [
    ("strains", [0, math.nan, .001]), ("strains", [0, True, 2]),
    ("elastic_modulus", math.nan), ("yield_strength", True),
])
def test_invalid_bilinear(tmp_path, key, value):
    settings = dict(model="bilinear", output_dir=str(tmp_path), strains=[0, .001],
                    elastic_modulus=200e9, yield_strength=400e6)
    settings[key] = value
    with pytest.raises((TypeError, ValueError)):
        router({"stress_strain": settings})
    assert not list(tmp_path.iterdir())
