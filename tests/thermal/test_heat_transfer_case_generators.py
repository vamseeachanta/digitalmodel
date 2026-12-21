"""The heat-transfer case generators write complete OpenFOAM case trees (no solver needed)."""

import importlib.util
import json
from pathlib import Path

import pytest

CASES = Path(__file__).resolve().parents[2] / "docs/api/cfd/cases/heat_transfer"


def load(case):
    spec = importlib.util.spec_from_file_location(f"mk_{case}", CASES / case / "make_case.py")
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def test_engine_room(tmp_path):
    setup = load("engine_room").write(tmp_path, 0.3, 10, "none")
    for f in ("system/blockMeshDict", "system/createPatchDict", "0.orig/T", "0.orig/U", "constant/g"):
        assert (tmp_path / f).is_file(), f
    assert setup["blocks"] == [80, 64, 40]
    assert sum(setup["heat_w"].values()) == pytest.approx(253833.3, rel=1e-5)
    assert "externalWallHeatFluxTemperature" in (tmp_path / "0.orig/T").read_text()


def test_engine_room_radiation_files(tmp_path):
    load("engine_room").write(tmp_path, 0.3, 10, "fvDOM")
    assert (tmp_path / "0.orig/IDefault").is_file()
    assert "fvDOM" in (tmp_path / "constant/radiationProperties").read_text()


def test_datacenter(tmp_path):
    mod = load("datacenter_row")
    from digitalmodel.thermal.datacenter import RowDesign

    setup = mod.write(tmp_path, RowDesign(10, 40.0, 0.0, 15.0, 20.0, 1.1), 0.1, 10)
    t = (tmp_path / "0.orig/T").read_text()
    assert t.count("outletMappedUniformInlet") == 10
    assert setup["supply_velocity_m_s"] == pytest.approx(29.158 / 1.19 / 3.6, rel=1e-3)


def test_cold_plate(tmp_path):
    mod = load("gpu_cold_plate")
    from digitalmodel.thermal.cold_plate import ColdPlate

    setup = mod.write(tmp_path, ColdPlate(), 10)
    assert setup["cells_block"] == [100, 120, 23]
    for r in ("water", "die", "tim", "copper"):
        assert (tmp_path / "0.orig" / r / "T").is_file()
        assert (tmp_path / "system" / r / "decomposeParDict").is_file()
    assert "(fluid (water) solid (die tim copper))" in (tmp_path / "constant/regionProperties").read_text()


def test_natick_vessel(tmp_path):
    setup = load("natick_vessel").write(tmp_path, 0.5, 240e3, 10, refine=1)
    bm = (tmp_path / "system/blockMeshDict").read_text()
    assert bm.count("hex (") == 8
    assert "wedge" in bm
    assert setup["q_flux_w_m2"] == pytest.approx(240e3 / setup["vessel"]["area_m2"])
    json.dumps(setup)
