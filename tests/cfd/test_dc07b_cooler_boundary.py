"""DC-07b: cooler terms from the log, the two variants and the stored record.

No solver runs here and the Zenodo data is not needed.
"""
from __future__ import annotations

import importlib
import json
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts/cfd/heat_transfer"))
b = importlib.import_module("dc07b_cooler_boundary")
BASE, OWN = b.load()
# 2-hour means of the door-closed cooler log (inrow_cooler_sensor_door_closed.txt), as reduced in DC-07
LOG = {"supply_c": 20.970013947001394, "return_c": 25.588842398884236, "cool_output": 4.04, "flow_metric": 8.07}
TERMS = b.cooler_terms(BASE, LOG)


def test_band_is_the_rung_7_band():
    assert OWN["band"] == BASE["band"]


def test_energy_balance_terms():
    rho = 1e5 * 28.9 / (8314.47 * (20.970013947 + 273.15))
    assert TERMS["rho_supply_kg_m3"] == pytest.approx(rho)
    assert TERMS["rise_k"] == pytest.approx(4.6188, abs=1e-4)
    # DC-07 removes 1 999 W with about 2.1 K of rise: the discrepancy the study tests
    assert TERMS["dc07_rise_k"] == pytest.approx(2.083, abs=1e-3)
    assert TERMS["balance_flow_m3_s"] * rho * 1000 * TERMS["rise_k"] == pytest.approx(1999.0)
    assert TERMS["log_load_w"] == pytest.approx(BASE["cooler"]["flow_m3_s"] * rho * 1000 * TERMS["rise_k"])


def test_cooler_balance_changes_only_the_cooler():
    cfg = b.variant_cfg(BASE, "cooler_balance", TERMS)
    assert cfg["cooler"]["flow_m3_s"] == pytest.approx(0.3662, abs=1e-4)
    assert cfg["cooler"]["supply_k"] == pytest.approx(294.12, abs=1e-3)
    assert cfg["table1"] == BASE["table1"]
    assert {k: v for k, v in cfg.items() if k != "cooler"} == {k: v for k, v in BASE.items() if k != "cooler"}


def test_log_load_scales_heat_and_keeps_flows():
    cfg = b.variant_cfg(BASE, "log_load", TERMS)
    assert cfg["cooler"] == BASE["cooler"]
    assert sum(r[3] for r in cfg["table1"]) == pytest.approx(TERMS["log_load_w"])
    assert [r[4] for r in cfg["table1"]] == [r[4] for r in BASE["table1"]]
    assert BASE["table1"][0][3] == 84          # the base config is not modified


def test_unknown_variant_rejected():
    with pytest.raises(ValueError):
        b.variant_cfg(BASE, "nonsense", TERMS)


def test_variant_root_links_shared_inputs(tmp_path):
    (tmp_path / "ref").mkdir()
    (tmp_path / "mesh-fine").mkdir()
    v = b.variant_root(tmp_path, "log_load")
    assert (v / "ref").is_symlink() and (v / "mesh-fine").is_symlink()
    assert not (v / "mesh-coarse").exists()
    b.variant_root(tmp_path, "log_load")       # idempotent


RESULTS = b.DOC / "results.json"


@pytest.mark.skipif(not RESULTS.is_file(), reason="no stored results")
def test_stored_record_is_consistent():
    out = json.loads(RESULTS.read_text())
    dc07 = json.loads((b.dc07.DOC / "results.json").read_text())
    for v, entry in out["variants"].items():
        for g, r in entry["runs"].items():
            base = dc07["runs"][f"table1-{g}"]["sensor_c"]
            assert r["sensitivity_k"] == pytest.approx([x - y for x, y in zip(r["sensor_c"], base)])
            # adiabatic walls: the cooler removes the heat put in (within 1 %)
            assert abs(r["cooler_heat_w"] - r["power_w"]) / r["power_w"] < 0.01
            # the energy balance puts the return air at the logged value
            assert r["return_c"] == pytest.approx(out["cooler_terms"]["supply_k"] - 273.15
                                                  + out["cooler_terms"]["rise_k"], abs=0.1)
        c = entry["comparison"]
        e = [row["E_k"] for row in c["rows"]]
        assert c["max_abs_error_k"] == pytest.approx(max(abs(x) for x in e))
        assert c["rung"] in ("pass", "fail", "unresolved")


def test_periodic_writes_edit_only_the_case_write_controls(tmp_path):
    ctrl = tmp_path / "controlDict"
    ctrl.write_text("endTime 4000;\nwriteInterval 4000;\npurgeWrite 0;\nfunctions\n{\n    p { writeInterval 10; }\n}\n")
    b._periodic_writes(ctrl, 4000)
    text = ctrl.read_text()
    assert "writeInterval 1000;" in text and "purgeWrite 2;" in text
    assert "writeInterval 10;" in text          # function objects keep their own interval


def test_an_extension_in_progress_is_not_finished(tmp_path):
    (tmp_path / "case_setup.json").write_text('{"iterations": 8000}')
    assert not b.finished(tmp_path)
    (tmp_path / "manifest.json").write_text('{"iterations": 4000}')     # copied from the first run
    assert not b.finished(tmp_path)
    (tmp_path / "manifest.json").write_text('{"iterations": 8000}')
    assert b.finished(tmp_path)
