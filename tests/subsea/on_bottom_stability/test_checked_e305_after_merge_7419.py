# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""#7419 after-merge read: a missing key is a ValueError, so the CLI returns 1.

On main ``router`` read ``g``, ``segments``, segment ``pipe`` and ``cases``
by bare indexing, so a deleted key raised KeyError through ``cli.main``.
The bad-input cases are generated from the keys ``router`` reads, deleting
each whole entry in turn, for the first and the last segment.
"""

from __future__ import annotations

import copy
import datetime
import json
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.subsea.on_bottom_stability import cli
from digitalmodel.subsea.on_bottom_stability.checked_e305 import BASENAME
from digitalmodel.subsea.on_bottom_stability.e305_workflow import router
from tests.subsea.on_bottom_stability.synthetic_e305_tables import make_synthetic_tables

EXAMPLE = (Path(__file__).resolve().parents[3]
           / "examples/workflows/on-bottom-stability-e305/input.yml")
TOP_KEYS = ("mode", "g", "segments")
SEGMENT_KEYS = ("id", "pipe", "cases")


def _params():
    params = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))[BASENAME]
    params.pop("outputs")
    return params


def _deletions():
    cases = [(f"top/{key}", ("top", key, None)) for key in TOP_KEYS]
    cases += [(f"segment{index}/{key}", ("segment", key, index))
              for index in (0, -1) for key in SEGMENT_KEYS]
    return cases


DELETIONS = _deletions()


def _delete(params, where, key, index):
    if where == "top":
        del params[key]
    else:
        del params["segments"][index][key]
    return params


@pytest.mark.parametrize("where,key,index", [d for _, d in DELETIONS],
                         ids=[name for name, _ in DELETIONS])
def test_router_refuses_each_missing_key_with_value_error(where, key, index):
    with pytest.raises(ValueError):
        router({BASENAME: _delete(_params(), where, key, index)})


@pytest.mark.parametrize("where,key,index", [d for _, d in DELETIONS],
                         ids=[name for name, _ in DELETIONS])
def test_cli_returns_1_for_each_missing_key(tmp_path, capsys, where, key, index):
    data = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))
    _delete(data[BASENAME], where, key, index)
    config = tmp_path / "bad.yml"
    config.write_text(yaml.safe_dump(data), encoding="utf-8")
    ledger = tmp_path / "L.json"
    assert cli.main(["checked", "--config", str(config), "--ledger-out", str(ledger)]) == 1
    captured = capsys.readouterr()
    assert captured.out == ""
    assert captured.err.startswith("E305 checked run failed:")
    assert not ledger.exists()


def test_router_refuses_a_missing_or_non_mapping_block():
    with pytest.raises(ValueError, match="missing"):
        router({})
    with pytest.raises(ValueError, match="mapping"):
        router({BASENAME: [1]})
    params = _params()
    params["segments"][-1]["pipe"] = [1.0]
    with pytest.raises(ValueError, match="pipe must be a mapping"):
        router({BASENAME: params})


@pytest.mark.parametrize("g", [
    float("nan"), float("inf"), None, True, np.bool_(True), 0.0, -10.0, 10.0 + 0j,
    np.timedelta64(10, "s"), datetime.timedelta(seconds=10), datetime.date(2026, 1, 1),
    "10.0", "1.2e", np.ma.masked, np.array(10.0),
], ids=["nan", "inf", "none", "bool", "np_bool", "zero", "negative", "complex",
        "np_timedelta", "timedelta", "date", "text", "malformed_text", "masked",
        "zero_d_array"])
def test_router_refuses_g_outside_its_domain(g):
    params = _params()
    params["g"] = g
    with pytest.raises((TypeError, ValueError)):
        router({BASENAME: params})


@pytest.mark.parametrize("g", [10, np.int64(10), np.float32(10.0)],
                         ids=["int", "np_int64", "np_float32"])
def test_router_accepts_numpy_and_integer_g_with_the_hand_value(g):
    params = _params()
    params["g"] = g
    result = router({BASENAME: params})[BASENAME + "_result"]
    # D = 1.2 m, U = 0.5 x 2 + 1 = 2 m/s; drag 0.5 x 1 x 1.2 x 3 x 4 = 7.2 N/m,
    # lift 0.5 x 1 x 1.2 x 2 x 4 = 4.8 N/m; (7.2 + 0.5 x 4.8) / 0.5 x 3 = 57.6,
    # x 1.25 = 72.0 N/m. g does not enter the demand.
    case = result["segments"][0]["cases"][0]
    assert case["required_weight_n_m"] == pytest.approx(72.0, rel=1e-12)


def test_tables_mode_refuses_a_reference_current_with_a_missing_field(tmp_path):
    path, _, _ = make_synthetic_tables(tmp_path)
    params = _params()
    params.update(mode="tables", tables_file=str(path), wiki_root=str(tmp_path))
    params["segments"] = params["segments"][:1]
    for case in params["segments"][0]["cases"]:
        for key in ("R", "Fw", "mu", "current_m_s"):
            case.pop(key)
        case.update(wave_velocity_m_s=0.1, period_s=1.0,
                    reference_current=dict(velocity_m_s=0.01, height_m=1.0, grain_size_m=1.0),
                    R_coordinates={"synthetic_coordinate": 1.0},
                    clay_coordinates={"synthetic_coordinate": 1.0})
    router({BASENAME: copy.deepcopy(params)})
    for field in ("velocity_m_s", "height_m", "grain_size_m"):
        bad = copy.deepcopy(params)
        del bad["segments"][0]["cases"][0]["reference_current"][field]
        with pytest.raises(ValueError, match=f"reference_current is missing {field}"):
            router({BASENAME: bad})


def test_ledger_out_equal_to_config_is_refused_and_input_kept(tmp_path, capsys):
    config = tmp_path / "input.yml"
    text = EXAMPLE.read_text(encoding="utf-8")
    config.write_text(text, encoding="utf-8")
    alias = tmp_path / "." / "input.yml"
    assert cli.main(["checked", "--config", str(config), "--ledger-out", str(alias)]) == 1
    assert config.read_text(encoding="utf-8") == text
    assert capsys.readouterr().out == ""


def test_empty_config_path_names_the_empty_path(capsys):
    assert cli.main(["checked", "--config", ""]) == 1
    err = capsys.readouterr().err
    assert "empty path" in err and "Is a directory" not in err


def test_example_still_runs_after_the_key_checks(capsys):
    assert cli.main(["checked", "--config", str(EXAMPLE)]) == 0
    out = json.loads(capsys.readouterr().out)
    assert out["g"] == 10.0
    assert len(out["sanity_checks"]) == 86
