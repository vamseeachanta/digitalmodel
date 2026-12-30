# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""PipeSpanInput builder from a stored OrcaFlex text model (#9055), solver-free."""
import copy
import math
import re
from datetime import datetime, timedelta

import numpy as np
import pytest
import yaml

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
from digitalmodel.subsea.pipeline.free_span.jumper_input import build_jumper_span_input
from digitalmodel.subsea.pipeline.free_span.models import EnvironmentType

SECTIONS = "LineType, Length, TargetSegmentLength"
# 6-inch jumper of the issue: OD 0.1683 m, ID 0.1429 m, 5 + 20 + 5 m, 0.048736 te/m.
MODEL = {
    "General": {"UnitsSystem": "SI"},
    "LineTypes": [
        {"Name": "Other", "OD": 0.5, "ID": 0.4, "MassPerUnitLength": 0.3, "E": 2.07e8},
        {"Name": "Jumper6", "OD": 0.1683, "ID": 0.1429, "MassPerUnitLength": 0.048736,
         "E": 2.07e8},
    ],
    "Lines": [
        {"Name": "Jumper", SECTIONS: [["Jumper6", 5, 1], ["Jumper6", 20, 1],
                                      ["Jumper6", 5, 1]]},
    ],
}
ENV = {
    "current_velocity_ms": 0.5,
    "seabed_gap_m": 0.3,
    "water_density_kgm3": 1025.0,
    "structural_damping": 0.005,
    "hydrodynamic_damping": 0.01,
    "sn_curve_class": "F",
}


def _model(**line_type):
    model = copy.deepcopy(MODEL)
    model["LineTypes"][1].update(line_type)
    return model


@pytest.fixture
def model_file(tmp_path):
    path = tmp_path / "jumper.yml"
    path.write_text(yaml.safe_dump(MODEL), encoding="utf-8")
    return path


def test_worked_case_from_yaml_file(model_file):
    inp = build_jumper_span_input(model_file, "Jumper", ENV)
    assert inp.od_m == pytest.approx(0.1683, rel=1e-12)
    assert inp.wt_m == pytest.approx(0.0127, rel=1e-9)
    # A = pi/4 (0.1683^2 - 0.1429^2) = 0.0062082 m^2; rho = 48.736 / A = 7850.3 kg/m^3
    assert inp.steel_density_kgm3 == pytest.approx(7850.0, abs=1.0)
    assert inp.span_length_m == pytest.approx(30.0, rel=1e-12)
    assert inp.e_modulus_pa == pytest.approx(2.07e11, rel=1e-12)  # 2.07e8 kPa
    for key, value in ENV.items():
        assert getattr(inp, key) == value


@pytest.mark.parametrize("edit", ["Length[2]", "length[2]", "LENGTH[2]"])
@pytest.mark.parametrize("from_file", [True, False])
def test_indexed_length_cannot_screen_the_unedited_span(tmp_path, edit, from_file):
    # OrcaFlex variation models use one-based section indices, and data
    # names are case-insensitive, so every case of Length[2] is an edit.
    model = _model()
    line = model["Lines"][0]
    line[SECTIONS] = [["Jumper6", length, 1] for length in (2, 4, 2)]
    line[edit] = 8
    source = model
    if from_file:
        source = tmp_path / "jumper.yml"
        source.write_text(yaml.safe_dump(model, sort_keys=False), encoding="utf-8")
    with pytest.raises(ValueError, match=re.escape(edit)):
        build_jumper_span_input(source, "Jumper", ENV)

    # Applying the edit to the table gives 2 + 8 + 2 m, over the span limit.
    line[SECTIONS][1][1] = line.pop(edit)
    span = build_jumper_span_input(model, "Jumper", ENV)
    assert span.span_length_m == 12
    assert FreespanVIVFatigue(span).assess().span_utilization == pytest.approx(1.2284, abs=1e-4)


def test_mapping_and_eix_route():
    od, id_ = 0.1683, 0.1429
    i_m4 = math.pi / 64.0 * (od**4 - id_**4)
    model = _model(E=None, EIx=2.07e8 * i_m4)
    del model["LineTypes"][1]["E"]
    inp = build_jumper_span_input(model, "Jumper", ENV)
    assert inp.e_modulus_pa == pytest.approx(2.07e11, rel=1e-9)


def test_returned_input_runs_through_facade(model_file):
    result = FreespanVIVFatigue(build_jumper_span_input(model_file, "Jumper", ENV)).assess()
    assert math.isfinite(result.fn_CF_hz) and result.fn_CF_hz > 0
    assert result.span_length_m == pytest.approx(30.0)


def test_optional_environment_fields_pass_through():
    env = dict(ENV, environment=EnvironmentType.IN_AIR, wave_velocity_ms=None,
               content_density_kgm3=np.int32(0))
    inp = build_jumper_span_input(MODEL, "Jumper", env)
    assert inp.environment is EnvironmentType.IN_AIR
    assert inp.wave_velocity_ms is None
    assert inp.content_density_kgm3 == 0.0


def test_unknown_line_name_refused():
    with pytest.raises(ValueError, match="line"):
        build_jumper_span_input(MODEL, "NoSuchLine", ENV)


@pytest.mark.parametrize("id_m", [0.1683, 0.2])
def test_id_not_below_od_refused(id_m):
    with pytest.raises(ValueError, match="ID"):
        build_jumper_span_input(_model(ID=id_m), "Jumper", ENV)


@pytest.mark.parametrize("units", ["US", "Units", None])
def test_non_si_units_refused(units):
    model = copy.deepcopy(MODEL)
    model["General"]["UnitsSystem"] = units
    with pytest.raises(ValueError, match="UnitsSystem"):
        build_jumper_span_input(model, "Jumper", ENV)


@pytest.mark.parametrize("bad", [float("nan"), math.inf, True, np.bool_(True), None, 1j,
                                 "0.17", np.ma.masked, timedelta(1), datetime(2026, 1, 1)])
@pytest.mark.parametrize("key", ["OD", "ID", "MassPerUnitLength", "E"])
def test_bad_line_type_value_refused(key, bad):
    with pytest.raises((TypeError, ValueError)):
        build_jumper_span_input(_model(**{key: bad}), "Jumper", ENV)


@pytest.mark.parametrize("bad", [float("nan"), 0, -5.0, True, None, "5"])
def test_bad_section_length_refused(bad):
    model = copy.deepcopy(MODEL)
    model["Lines"][0][SECTIONS][0][1] = bad
    with pytest.raises((TypeError, ValueError)):
        build_jumper_span_input(model, "Jumper", ENV)


@pytest.mark.parametrize("key", ["OD", "MassPerUnitLength"])
def test_missing_line_type_column_refused(key):
    model = copy.deepcopy(MODEL)
    del model["LineTypes"][1][key]
    with pytest.raises(ValueError, match=key):
        build_jumper_span_input(model, "Jumper", ENV)


def test_mixed_line_types_refused():
    model = copy.deepcopy(MODEL)
    model["Lines"][0][SECTIONS][1][0] = "Other"
    with pytest.raises(ValueError, match="one line type"):
        build_jumper_span_input(model, "Jumper", ENV)


@pytest.mark.parametrize("key", list(ENV))
def test_missing_environment_field_refused(key):
    env = {k: v for k, v in ENV.items() if k != key}
    with pytest.raises(ValueError, match=key):
        build_jumper_span_input(MODEL, "Jumper", env)


@pytest.mark.parametrize("bad", [float("nan"), -math.inf, True, None, 1j, "0.5",
                                 np.ma.masked, timedelta(1)])
def test_bad_environment_value_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        build_jumper_span_input(MODEL, "Jumper", dict(ENV, current_velocity_ms=bad))


@pytest.mark.parametrize("key", ["od_m", "span_length_m", "not_a_field"])
def test_environment_cannot_override_model_or_add_fields(key):
    with pytest.raises(ValueError, match=key):
        build_jumper_span_input(MODEL, "Jumper", dict(ENV, **{key: 1.0}))


@pytest.mark.parametrize("bad", ["", 7, None])
def test_bad_sn_class_refused(bad):
    with pytest.raises((TypeError, ValueError)):
        build_jumper_span_input(MODEL, "Jumper", dict(ENV, sn_curve_class=bad))


def test_edge_values_from_decimal_inputs():
    # Sections built from 0.1 steps: 300 x 0.1 m sum to 30 m within float rounding.
    model = copy.deepcopy(MODEL)
    model["Lines"][0][SECTIONS] = [["Jumper6", 0.1, 0.1]] * 300
    inp = build_jumper_span_input(model, "Jumper", dict(ENV, seabed_gap_m=0.0,
                                                        current_velocity_ms=0.0))
    assert math.isclose(inp.span_length_m, 30.0, rel_tol=1e-9)
    # A solid section (ID = 0) is on the lower edge and is accepted.
    solid = build_jumper_span_input(_model(ID=0.0, MassPerUnitLength=0.17463),
                                    "Jumper", ENV)
    assert solid.wt_m == pytest.approx(0.1683 / 2.0)


@pytest.mark.parametrize("name", [None, "", False])
def test_unnamed_line_cannot_supply_a_span(name):
    model = _model()
    if name is None:
        del model["Lines"][0]["Name"]
    else:
        model["Lines"][0]["Name"] = name
    with pytest.raises(ValueError, match="name"):
        build_jumper_span_input(model, name, ENV)


@pytest.mark.parametrize("name", ["", True])
def test_line_type_needs_a_name(name):
    model = _model(Name=name)
    model["Lines"][0][SECTIONS] = [[name, 30, 1]]
    with pytest.raises(ValueError, match="name"):
        build_jumper_span_input(model, "Jumper", ENV)


def test_ambiguous_section_tables_have_no_unique_span():
    model = _model()
    line = model["Lines"][0]
    # The first table totals 5 + 20 + 5 = 30 m, the second totals 60 m.
    line["LineType, Length"] = [["Jumper6", 60]]
    with pytest.raises(ValueError, match="section table"):
        build_jumper_span_input(model, "Jumper", ENV)
    del line[SECTIONS]
    assert build_jumper_span_input(model, "Jumper", ENV).span_length_m == 60
