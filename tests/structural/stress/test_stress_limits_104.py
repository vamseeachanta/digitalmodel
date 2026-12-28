"""Closed-end Lamé, circular shaft torsion and synthetic coupon checks."""

import math

import numpy as np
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


@pytest.mark.parametrize("first_stress", [0, 1])
def test_invalid_initial_modulus_stops_model_comparison(first_stress):
    # The later 200 GPa response cannot establish the first segment's slope.
    curve = ss.StressStrainCurve(
        [0, .00001, .0005, .001, .0015, .002],
        [first_stress, 0, 100, 200, 300, 400],
    )
    results = ss.StressStrainAnalyzer().compare_models(curve)
    for model in ("linear_elastic", "bilinear", "ramberg_osgood"):
        assert set(results[model]) == {"error"}
        assert "elastic modulus" in results[model]["error"]
    with pytest.raises(ValueError, match="elastic modulus"):
        curve.get_elastic_modulus()


def test_initial_modulus_rejects_overflow():
    curve = ss.StressStrainCurve([0, 1e-310], [0, 1])
    with pytest.raises(ValueError, match="elastic modulus"):
        curve.get_elastic_modulus()


def test_initial_modulus_promotes_int32_before_subtraction():
    # A 4 GPa rise over 0.02 strain gives 200 GPa, even with a later plateau.
    stresses = np.array([-2_000_000_000, 2_000_000_000, 2_000_000_000], dtype=np.int32)
    curve = ss.StressStrainCurve([-.01, .01, .02], stresses)
    assert curve.get_elastic_modulus() == pytest.approx(200e9)


@pytest.mark.parametrize("column", ["strains", "stresses"])
@pytest.mark.parametrize("bad", [
    [0, True, 2], [0, np.bool_(True), 2], [0, 1, math.nan], [0, 1, None],
    [0, 1, np.timedelta64(2, "s")], [0, 1, np.datetime64("2026-01-01")],
    [0, 1, 2 + 0j], [0, 1, "bad"], [0, 1, "2"], [math.nan] * 3,
    np.ma.array([0, 1, 2], mask=[False, False, True]), np.array([[0], [1], [2]]),
])
def test_coupon_rejects_invalid_samples(column, bad):
    data = dict(strains=[0, 1, 2], stresses=[0, 100, 200])
    data[column] = bad
    with pytest.raises(ValueError, match=column):
        ss.StressStrainCurve(**data)


def test_initial_modulus_rechecks_edited_curve():
    curve = ss.StressStrainCurve([0, .001, .002], [0, 200, 400])
    curve.stresses[-1] = math.nan
    with pytest.raises(ValueError, match="stresses"):
        curve.get_elastic_modulus()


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


def test_engineering_properties_require_a_curve():
    with pytest.raises(ValueError, match="curve"):
        ss.StressStrainAnalyzer().calculate_engineering_properties(None)


@pytest.mark.parametrize("plateau", [398, 380])
def test_unsigned_stress_drop_matches_float_coupon(plateau):
    strains = [0, .001, .002, .0021, .003, .005]
    stresses = np.array([0, 200, 400, plateau, plateau, plateau], dtype=np.uint16)
    analyze = ss.StressStrainAnalyzer().calculate_engineering_properties
    unsigned = analyze(ss.StressStrainCurve(strains, stresses))
    floating = analyze(ss.StressStrainCurve(strains, stresses.astype(float)))

    # E * strain rises from 400 to 420 MPa. The gap to 1.01 * stress
    # starts at -4 MPa and ends at 420 - 1.01 * plateau.
    fraction = 4 / (4 + 420 - 1.01 * plateau)
    expected = 400 - (400 - plateau) * fraction
    assert unsigned["proportional_limit"] == pytest.approx(expected)
    assert unsigned == floating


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


def test_proportional_needs_bracket():
    # Nonzero first strain: E = (400 - 200) / (0.003 - 0.001) = 100,000 MPa,
    # so E*strain - stress = -100, -100, 0 MPa.  Samples 0 and 1 both lie
    # beyond the 1 % line (100 > 2 and 100 > 4 MPa): no bracketed crossing.
    # The unbracketed interpolation gave 200 + 49 * 200 = 10,000 MPa.
    analyzer = ss.StressStrainAnalyzer()
    curve = analyzer.generate_curve(ss.MaterialModel.BILINEAR, [0.001, 0.003, 0.004],
                                    elastic_modulus=200000, yield_strength=400,
                                    hardening_modulus=0)
    props = analyzer.calculate_engineering_properties(curve)
    assert props["ultimate_strength"] == 400
    assert props["proportional_limit"] is None


@pytest.mark.parametrize("source", ss.YIELD_STRENGTH_SOURCES)
def test_fit_metadata_reused(source):
    curve = ss.StressStrainAnalyzer().generate_curve(
        ss.MaterialModel.RAMBERG_OSGOOD, [0, .00325], elastic_modulus=200000,
        yield_strength=250, k=.002, n=10, yield_strength_source=source)
    assert curve.stresses[1] == pytest.approx(250)
    assert curve.fitted_parameters["yield_strength_source"] == source


def test_compare_reuses_fit():
    pytest.importorskip("scipy")
    stress = [0, 100, 200, 300]  # linear: never reaches the 0.2 % offset line
    for data in (CURVE, ss.StressStrainCurve([s / 200000 for s in stress], stress)):
        result = ss.StressStrainAnalyzer().compare_models(
            data, [ss.MaterialModel.RAMBERG_OSGOOD])["ramberg_osgood"]
        assert "error" not in result
        assert result["parameters"]["yield_strength_source"] in ss.YIELD_STRENGTH_SOURCES


@pytest.mark.parametrize("key,value", [
    ("yield_strength_source", "offset"), ("yield_strength_source", 1.0),
    ("yield_strength_source", True), ("yield_strength_source", b"offset_0.2pct"),
    ("k", "0.002"), ("k", math.nan), ("n", True), ("n", __import__("numpy").bool_(True)),
    ("n", __import__("numpy").timedelta64(10)), ("k", 0.002 + 0j),
])
def test_bad_model_keyword(key, value):
    settings = dict(elastic_modulus=200000, yield_strength=250, k=.002, n=10)
    settings[key] = value
    with pytest.raises((TypeError, ValueError)):
        ss.StressStrainAnalyzer().generate_curve(ss.MaterialModel.RAMBERG_OSGOOD,
                                                 [0, .00325], **settings)


def test_int32_parameter():
    import numpy as np
    curve = ss.StressStrainAnalyzer().generate_curve(
        ss.MaterialModel.LINEAR_ELASTIC, np.array([0, 1], dtype=np.int32),
        elastic_modulus=np.int32(200))
    assert curve.stresses == [0, 200]
