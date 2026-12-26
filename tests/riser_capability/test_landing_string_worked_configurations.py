import math

import pytest

from digitalmodel.drilling_riser.landing_string import bore_stress
from scripts.riser_capability.build_landing_string_worked_configurations import (
    cases, evaluate, main,
)


def test_thick_wall():
    # OD 4, ID 2, axial 1 MPa, inside 3 MPa and outside zero.
    # Principal stresses 5, 1, -3 MPa. Allowable 10 MPa.
    r = bore_stress(4, 1, 1e6, 3e6, 0, 20e6, 0.5)
    assert r.hoop_pa == pytest.approx(5e6)
    assert r.utilisation == pytest.approx(math.sqrt(48) / 10)


@pytest.mark.parametrize("ratio", [0, -1, 1.1, math.nan])
def test_ratio(ratio):
    with pytest.raises(ValueError):
        bore_stress(4, 1, 1e6, 3e6, 0, 20e6, ratio)


@pytest.mark.parametrize("case", list(cases()), ids=lambda c: str(c["length_m"]))
def test_uniform_solution(case):
    length = case["length_m"]
    result = evaluate(case)
    area = math.pi * 0.016 * (0.168275 - 0.016)
    bore = math.pi * (0.168275/2 - 0.016)**2
    # Equal fluid densities leave steel minus displaced fluid.
    hook = 300000 + (7850 - 1050)*9.81*area*length
    assert result["hook_load_n"] == pytest.approx(hook)
    # Bottom true load plus half the weight in air.
    bottom = 300000 + 10e6*bore - 1050*9.81*length*area
    expected = (bottom + 7850*9.81*area*length/2)*length/(207e9*area)
    assert result["axial_stretch_m"] == pytest.approx(expected)
    assert result["ends"][0]["utilisation"] > result["ends"][1]["utilisation"]


def test_drift():
    assert len(list(cases())) == 3
    assert main(["--check"]) == 0
