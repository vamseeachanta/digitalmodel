"""Report revision Y (#7103): slope_profile preflight on the synthetic profile; F49 to F51.

The profile is the synthetic one of docs/examples/slope-profile-preflight.md.
"""

from copy import deepcopy
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.geotechnical.slope_profile import validate_profile

PROFILE = {
    "units": "SI",
    "ground_surface_m": [[0, 10], [10, 10], [20, 0], [40, 0]],
    "bottom_elevation_m": -10,
    "water_unit_weight_kn_m3": 9.81,
    "water_table_m": [[0, -1], [40, -1]],
    "layers": [
        {"gamma_kn_m3": 18, "saturated_unit_weight_kn_m3": 20, "Su_kpa": 5,
         "su_gradient_kpa_per_m": 1.5, "reference_elevation_m": 10},
        {"top_boundary_m": [[0, -2], [40, -2]], "unit_weight_kn_m3": 20,
         "saturated_unit_weight_kn_m3": 21, "c_kpa": 2, "phi_deg": 30},
    ],
    "circles": [{"x_m": 10, "y_m": 15, "radius_m": 20}],
}


def changed(**updates):
    data = deepcopy(PROFILE)
    data.update(updates)
    return data


def test_synthetic_profile_is_canonicalised():
    out = validate_profile(PROFILE)
    upper, lower = out["layers"]
    assert upper["unit_weight_kn_m3"] == 18.0 and "gamma_kn_m3" not in upper
    assert upper["su_kpa"] == 5.0 and "Su_kpa" not in upper
    assert upper["top_boundary_m"] == [[0.0, 10.0], [10.0, 10.0], [20.0, 0.0], [40.0, 0.0]]
    assert lower["c_kpa"] == 2.0 and lower["phi_deg"] == 30.0
    assert out["seismic_coefficient"] == 0.0
    assert PROFILE["layers"][0]["gamma_kn_m3"] == 18  # the input is not mutated


@pytest.mark.parametrize("data", [
    changed(bottom_elevation_m=10**400),
    changed(circles=[{"x_m": 10, "y_m": 15, "radius_m": 10**400}]),
])
def test_f49_integer_too_large_for_a_float_is_value_error(data):
    with pytest.raises(ValueError, match="finite number"):
        validate_profile(data)


@pytest.mark.parametrize("data", [
    changed(layers=None),
    changed(layers=[PROFILE["layers"][0], 5]),
    changed(layers=[PROFILE["layers"][0], ["unit_weight_kn_m3"]]),
    changed(circles=None),
    changed(circles=[5]),
    changed(circles=[["x_m", "y_m", "radius_m"]]),
])
def test_f50_layers_and_circles_must_be_mappings_in_a_sequence(data):
    with pytest.raises(ValueError, match="layer|circle"):
        validate_profile(data)


def test_f51_numpy_integer_reads_as_its_float_value():
    out = validate_profile(changed(bottom_elevation_m=np.int64(-10)))
    assert out == validate_profile(PROFILE)
    assert type(out["bottom_elevation_m"]) is float and out["bottom_elevation_m"] == -10.0


def test_f51_numpy_boolean_is_still_refused():
    with pytest.raises(ValueError, match="finite number"):
        validate_profile(changed(bottom_elevation_m=np.bool_(True)))


@pytest.mark.parametrize("duration", [np.timedelta64(-10, "ns"), np.timedelta64("NaT")])
def test_f51_duration_is_not_an_elevation(duration):
    with pytest.raises(ValueError, match="bottom_elevation_m"):
        validate_profile(changed(bottom_elevation_m=duration))


def test_f51_checked_floats_reach_the_workbook():
    from openpyxl import Workbook

    from digitalmodel.geotechnical.slope_stability import _populate_workbook

    data = changed()
    data["circles"][0]["radius_m"] = Fraction(41, 2)
    for layer in data["layers"]:
        layer["saturated_unit_weight_kn_m3"] = Fraction(43, 2)
        layer["permeability_m_s"] = Fraction(1, 1000)
    data["seepage"] = {
        "element_size_m": Fraction(1, 2),
        "heads_m": [{"head_m": Fraction(3, 2), "boundary_m": [[x, -10], [x, 0]]}
                    for x in (0, 40)],
    }
    out = validate_profile(data)
    workbook = Workbook()
    for name in ("main", "profile", "mat", "piezo", "circles", "seep bc"):
        workbook.create_sheet(name)
    _populate_workbook(workbook, out)
    assert workbook["circles"]["H3"].value == 20.5
    assert workbook["seep bc"]["F3"].value == 1.5
    assert type(out["seepage"]["element_size_m"]) is float
    for layer in out["layers"]:
        assert type(layer["saturated_unit_weight_kn_m3"]) is float
        assert type(layer["permeability_m_s"]) is float
