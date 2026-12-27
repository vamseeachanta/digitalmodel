"""Synthetic fatigue regressions for the S-N API, spectral methods and weld checks."""

import numpy as np
import pandas as pd
import pytest

from digitalmodel.fatigue import sn_library_api as sn, spectral_fatigue as spectral
from digitalmodel.fatigue import weld_classification as weld, weld_fatigue_quickcheck as quick
from digitalmodel.fatigue import workflow

D = "DNV-RP-C203:D:air"


@pytest.mark.parametrize("field,value", [
    ("knee_point", np.nan), ("knee_point", 0), ("m1", -3), ("m2", 0),
    ("log_a1", np.inf), ("log_a2", np.nan),
])
def test_invalid_curve(field, value):
    curve = sn.get_curve(D)
    assert sn.calculate_endurance(curve, 100) == pytest.approx(10**12.164 / 100**3)
    with pytest.raises(ValueError, match=field):
        sn.calculate_endurance(curve.model_copy(update={field: value}), 100)


@pytest.mark.parametrize("description,joint,full,expected", [
    ("partial-penetration butt weld", "butt", True, "W3"),
    ("partial   penetration butt weld", "butt", True, "W3"),
    ("load-carrying bracket attachment fillet weld root failure", "fillet", False, "W3"),
    ("rolled plate with machine gas-cut edges", "", True, "B2"),
    ("rolled plate with sheared edges", "", True, "B2"),
    ("rolled plate without sheared edges", "", True, "B1"),
    ("rolled plate with no flame-cut edges", "", True, "B1"),
])
def test_governing_detail(description, joint, full, expected):
    detail = weld.WeldDetail(description=description, joint_type=joint, full_penetration=full)
    category = weld.classify_weld_detail(detail).dnv_class
    assert category == expected
    # C203 air, first segment.
    stress, log_a, m = {"W3": (100, 10.970, 3), "B2": (200, 14.885, 4),
                        "B1": (200, 15.117, 4)}[expected]
    curve = sn.get_curve(f"DNV-RP-C203:{category}:air")
    assert sn.calculate_endurance(curve, stress) == pytest.approx(10**log_a / stress**m)


def test_aws_source():
    # AWS D1.1/D1.1M:2020 preview, contents p. 13.
    citations = [s for s in weld.__doc__.splitlines() if "AWS" in s]
    assert len(citations) == 2 and all("Table 4.5" in s for s in citations)


def test_compare_rejects_boolean():
    with pytest.raises(TypeError):
        sn.compare_curves([D], np.array([100, False], dtype=object))


@pytest.mark.parametrize("f,psd", [
    ([0, 2, 1, 3, 4], [0, 0, 100, 10, 0]), ([0, 1, 1], [0, 1, 0]),
    ([0, 1, 2], [0, -1, 0]), ([0, np.inf], [1, 2]), ([0, 1], [np.nan, 2]),
])
def test_spectral_samples(f, psd):
    with pytest.raises(ValueError):
        spectral.compute_spectral_moments(f, psd)
    ordered = spectral.compute_spectral_moments(range(5), [0, 100, 0, 10, 0])
    assert ordered.m0 == 110
    assert spectral.dirlik_damage(ordered, 3, 12).damage_rate == pytest.approx(4.21285e-8, rel=1e-5)


@pytest.mark.parametrize("method", [spectral.narrow_band_damage, spectral.wirsching_light_damage,
                                    spectral.benasciutti_tovo_damage])
@pytest.mark.parametrize("slope,intercept", [(True, 12), (3, np.inf), (3, False)])
def test_spectral_parameters(method, slope, intercept):
    line = spectral.compute_spectral_moments([0, 1, 2], [0, 100, 0])
    with pytest.raises(ValueError):
        method(line, slope, intercept)
    # Rayleigh stress range moment at one cycle per second.
    assert method(line, 3, 12).damage_rate == pytest.approx(3.00795e-8, rel=1e-5)


@pytest.mark.parametrize("stress,count", [(True, 60000), (100, False)])
def test_boolean_bin(stress, count):
    rows = [dict(stress_range=stress, cycles=count)]
    with pytest.raises(ValueError):
        quick.run_from_config(dict(weld_class="D", histogram=rows))
    with pytest.raises(ValueError):
        quick.weld_fatigue_quickcheck(pd.DataFrame(rows), weld_class="D")


@pytest.mark.parametrize("grid", [[False, 100], [True, 100], dict(start=True, stop=100, num=2)])
def test_boolean_grid(grid):
    with pytest.raises(TypeError):
        workflow._stress_ranges(dict(stress_ranges=grid))


@pytest.mark.parametrize("env,table", [("air", 1), ("seawater_cp", 2), ("free_corrosion", 3)])
def test_report_source(env, table):
    result = quick.weld_fatigue_quickcheck([quick.StressBin(100, 1)], weld_class="D", environment=env)
    assert f"DNV-RP-C203 (2011) Table 2-{table}" in quick.result_to_html(result)
    if table == 3:
        assert result.total_damage == pytest.approx(25 / (10**11.687 / 100**3))
