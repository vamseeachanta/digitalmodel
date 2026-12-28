"""Outside-diameter pressure and plane-stress von Mises checks, inches and psi."""

import math

import numpy as np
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


def wall(result):
    return result.get("MinimumWallThickness", result.get("MinimumWallThickness_Pressure"))


def test_outside_diameter(methods):
    # 49 CFR 192.105(a) uses 2StFET/D. Section 195.106(a) uses 2StEF/D.
    # With T = 1 both give 2 x 60000 x .6 x .6 / 12 = 3600 psi.
    result = methods[0](case(t=.6, Pi=1800))
    assert result["MaximumDesignPressure"] == pytest.approx(3600)
    assert wall(result) == pytest.approx(.3)
    assert methods[0](case(t=.3))["MaximumDesignPressure"] == pytest.approx(1800)
    # 3700 psi exceeds the 3600 psi limit of the 0.6 in wall: 3700 x 12 / 72000 = 0.616667 in.
    assert wall(methods[0](case(t=.6, Pi=3700))) == pytest.approx(.616667, abs=1e-6)


def test_wall_exhausted(methods):
    with pytest.raises(ValueError, match="D/2"):
        methods[0](case(Pi=36000))


def test_exhausted(methods):
    for check in methods[1:]:
        with pytest.raises(ValueError):
            check(case(T1=20, T2=240))


def test_external_pressure_gives_no_credit(methods):
    # 49 CFR 192.105 / 195.106 use gauge design pressure: Po changes neither result.
    # 1200 x 12 / 72000 = 0.2 in; 2 x 36000 x 0.25 / 12 = 1500 psi.
    for po in (0, 500, 1600):
        result = methods[0](case(Po=po))
        assert wall(result) == pytest.approx(.2)
        assert result["MaximumDesignPressure"] == pytest.approx(1500)
    for check in methods[1:]:
        assert check(case(Po=1600)) == check(case(Po=0)) | {"Po": 1600}


def test_numpy_integers(methods):
    result = methods[0](case(D=np.int32(12), Pi=np.int64(1800), t=.6))
    assert result["MaximumDesignPressure"] == pytest.approx(3600)


@pytest.mark.parametrize("values", [
    dict(t=0), dict(t=math.nan), dict(F=72), dict(T=True), dict(t=6), dict(S=None),
    dict(Pi="1200"), dict(Po=np.timedelta64(1, "s")), dict(D=np.bool_(True)),
    dict(WeldFactor=1j), dict(Pi=-1), dict(Po=-1), dict(Pi=np.timedelta64(5, "s")),
])
def test_bad_domain(methods, values):
    for check in methods:
        with pytest.raises((ValueError, TypeError)):
            check(case(**values))


@pytest.mark.parametrize("values", [dict(Poissionsratio=.5), dict(E=math.nan), dict(T1=None),
                                    dict(Alpha=True)])
def test_bad_restraint_domain(methods, values):
    for check in methods[1:]:
        with pytest.raises((ValueError, TypeError)):
            check(case(**values))
