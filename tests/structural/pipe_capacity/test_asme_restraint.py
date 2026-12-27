"""Modified Barlow and plane-stress von Mises checks, inches and psi."""

import math

import pytest

from digitalmodel.structural.pipe_capacity.custom import ASMEMethods as asme


@pytest.fixture(params=["ASMEB314", "ASMEB318"])
def methods(request):
    return [getattr(asme, request.param + name)
            for name in ("InternalPressure", "LogitudinalStress", "EquivalentStress")]


def case(**changes):
    data = dict(D=12, t=.25, S=60000, F=.6, WeldFactor=1, T=1, Pi=1200, Po=0,
                Condition="Restrained", E=30e6, Alpha=.000006, T1=70, T2=70, Poissionsratio=.3)
    return {**data, **changes}


def test_vm_root(methods):
    result = methods[2](case(T1=220))
    h = result["Stress_Hoop"]
    longitudinal = .3 * h - 27000
    assert math.sqrt(h*h - h*longitudinal + longitudinal**2) == pytest.approx(36000)
    assert result["MinimumWallThickness_Equivalent"] == pytest.approx(.345935, abs=.000001)


@pytest.mark.parametrize("key", ["Stress_Axial", "Stress_Moment", "Stress_Torsion"])
def test_unsupported_load(methods, key):
    for check in methods[1:]:
        data = case(**{key: 30000})
        with pytest.raises(ValueError, match=key):
            check(data)
        assert data == case(**{key: 30000})


def test_required_regime(methods):
    result = methods[0](case(t=.6, Pi=1800))
    assert result["MaximumDesignPressure"] == pytest.approx(72000 * .6 / 11.4)
    assert result.get("MinimumWallThickness", result.get("MinimumWallThickness_Pressure")) == .3
    assert methods[0](case(t=.3))["MaximumDesignPressure"] == 1800


def test_exhausted(methods):
    for check in methods[1:]:
        with pytest.raises(ValueError):
            check(case(T1=20, T2=240))


def test_external_pressure(methods):
    result = methods[0](case(Po=1600))
    assert result.get("MinimumWallThickness", result.get("MinimumWallThickness_Pressure")) == 0


@pytest.mark.parametrize("values", [dict(t=0), dict(t=math.nan), dict(F=72), dict(T=True), dict(t=6)])
def test_bad_domain(methods, values):
    for check in methods:
        with pytest.raises(ValueError):
            check(case(**values))
