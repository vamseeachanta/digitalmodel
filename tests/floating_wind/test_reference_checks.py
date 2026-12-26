"""Regressions against the packaged reference inputs, without licensed solves."""

import numpy as np
import pytest

from digitalmodel.floating_wind import iti_barge_orcaflex_spec, mit_nrel_tlp_orcaflex_spec
from digitalmodel.floating_wind.fowt_static_checks import hydro_and_weight, model_from_spec, natural_periods
from digitalmodel.floating_wind.iea15_flexible_spec import tower_sections
from digitalmodel.floating_wind.iea15_mass_basis import mass_basis
from digitalmodel.floating_wind.iea15_orcaflex_spec import build_spec, load_sources


def test_buoyancy_moment_about_origin():
    spec = build_spec(*load_sources())
    model = model_from_spec(spec)
    reference = hydro_and_weight(model, np.zeros(6))
    spec["fowt"]["hull"]["centre_of_buoyancy"] = [0.5, 0.25, -13.63]
    load = hydro_and_weight(model_from_spec(spec), np.zeros(6))
    buoyancy = 1025 * 9.80665 * 20206.34889
    np.testing.assert_allclose((load - reference)[3:5], [0.25 * buoyancy, -0.5 * buoyancy])
    assert load[4] / 1e6 == pytest.approx(-169.456, abs=0.001)


@pytest.mark.parametrize("missing", [("anchors",), ("fairleads", "anchors")])
def test_mooring_count_before_pairing(missing):
    basis, data = load_sources()
    for key in missing:
        basis["mooring"][key]["value"].pop()
    with pytest.raises(ValueError, match="line_count"):
        build_spec(basis, data)


@pytest.mark.parametrize("count", [0, -1, True, 1.5])
def test_invalid_taper_count(count):
    with pytest.raises(ValueError, match="taper_subsections"):
        tower_sections(load_sources()[1], count)


def test_added_mass_choice_is_boolean():
    basis, data = load_sources()
    model = model_from_spec(build_spec(basis, data))
    with pytest.raises(ValueError, match="infinite_frequency_added_mass"):
        natural_periods(model, data, np.zeros(6), infinite_frequency_added_mass="False")


def test_published_mass_must_be_table_sum():
    basis, data = load_sources()
    spec = build_spec(basis, data)
    assert basis["published"]["system_mass"]["value"] == (17839 + 1263 + 991) * 1000
    result = mass_basis(spec, basis)
    assert result["still_water_heave_at_published_mass"] == pytest.approx(-0.003987, abs=1e-6)
    basis["published"]["system_mass"]["value"] = 20000000
    with pytest.raises(ValueError, match="Table 1"):
        mass_basis(spec, basis)


@pytest.mark.parametrize("source,build", [
    (iti_barge_orcaflex_spec, iti_barge_orcaflex_spec.build_iti_barge_spec),
    (mit_nrel_tlp_orcaflex_spec, mit_nrel_tlp_orcaflex_spec.build_mit_nrel_tlp_spec),
])
def test_thrust_requires_hub(source, build):
    with pytest.raises(ValueError, match="hub"):
        build(*source.load_sources(), thrust_kN=500)
