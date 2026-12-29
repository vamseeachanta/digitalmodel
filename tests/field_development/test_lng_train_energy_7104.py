# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Input and overflow refusals of lng_train_energy found by the module report (#7104)."""

import json
from pathlib import Path

import pytest

from digitalmodel.field_development.lng_train_energy import Cited, cargoes_per_year, run_inputs, storage_hours, train_balance

INPUTS = Path(__file__).parent / "data/lng_typical_train_inputs.json"


def synthetic(value):
    return Cited(value, "synthetic")


def balance(**overrides):
    args = dict(capacity_mtpa=synthetic(8.76), stream_days=synthetic(365),
                specific_power_kwh_per_t=synthetic(250), driver_efficiency=synthetic(0.4),
                lng_lhv_mj_per_kg=synthetic(50))
    args.update(overrides)
    return train_balance(**args)


def test_synthetic_docstring_case_unchanged():
    # 8.76 Mt/a over 8760 h = 1000 t/h; x 250 kWh/t = 250 MW; / 0.4 x 3.6 / 50 = 45 t/h.
    r = balance()
    assert r.lng_t_per_h == pytest.approx(1000.0, rel=1e-15)
    assert r.shaft_power_mw == pytest.approx(250.0, rel=1e-15)
    assert r.fuel_t_per_h == pytest.approx(45.0, rel=1e-15)


@pytest.mark.parametrize("overrides", [
    {"capacity_mtpa": synthetic(1e300)},  # LNG rate overflows
    {"specific_power_kwh_per_t": synthetic(1e306)},  # shaft power overflows (1000 t/h x 1e306)
    {"lng_lhv_mj_per_kg": synthetic(1e-320)},  # fuel rate overflows
])
def test_train_balance_refuses_overflow(overrides):
    with pytest.raises(ValueError, match="finite"):
        balance(**overrides)


def test_storage_and_cargoes_refuse_overflow():
    with pytest.raises(ValueError, match="finite"):
        storage_hours(working_volume_m3=synthetic(1e300), lng_density_kg_m3=synthetic(1e300), lng_t_per_h=1.0)
    with pytest.raises(ValueError, match="finite"):
        cargoes_per_year(capacity_mtpa=synthetic(1e300), cargo_m3=synthetic(1e-300), lng_density_kg_m3=synthetic(1e-10))


@pytest.mark.parametrize("source", [None, 0, 1.5, b"bytes"])
def test_cited_refuses_a_non_text_source(source):
    with pytest.raises(TypeError, match="source"):
        Cited(5.0, source)


@pytest.mark.parametrize("source", [None, 0])
def test_run_inputs_refuses_a_non_text_source(source):
    inputs = json.loads(INPUTS.read_text(encoding="utf-8"))
    inputs["stream_days"]["source"] = source
    with pytest.raises(TypeError, match="source"):
        run_inputs(inputs)


@pytest.mark.parametrize("missing", ["cargo_m3", "tanks", "capacity_mtpa_per_train"])
def test_run_inputs_names_a_missing_input(missing):
    # F3: a missing key raised a bare KeyError('cargo_m3') after part of the work.
    inputs = json.loads(INPUTS.read_text(encoding="utf-8"))
    del inputs[missing]
    with pytest.raises(ValueError, match=f"input set is missing: {missing}$"):
        run_inputs(inputs)


def test_run_inputs_lists_every_missing_input_in_order():
    inputs = json.loads(INPUTS.read_text(encoding="utf-8"))
    for key in ("tanks", "stream_days"):
        del inputs[key]
    with pytest.raises(ValueError, match="input set is missing: stream_days, tanks$"):
        run_inputs(inputs)


@pytest.mark.parametrize("item", [5.0, {"value": 5.0}, {"source": "x"}, None])
def test_run_inputs_refuses_an_item_without_value_and_source(item):
    inputs = json.loads(INPUTS.read_text(encoding="utf-8"))
    inputs["cargo_m3"] = item
    with pytest.raises(ValueError, match="cargo_m3 must be an object with 'value' and 'source'"):
        run_inputs(inputs)


def test_run_inputs_refuses_a_non_mapping_input_set():
    with pytest.raises(TypeError, match="inputs must be a mapping"):
        run_inputs([])
