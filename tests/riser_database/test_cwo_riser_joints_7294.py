"""Open-water completion/workover riser joint catalogue (#7294).

The row is the 7-3/8 in bore system of the public Aquaterra Energy AQC-CW
brochure (page 2, "Technical specifications"). The SI comparators below are
written with exact unit factors only; they do not import the code under test.
"""

import json
import math
import shutil

import numpy as np
import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.riser_database import cwo_riser_joints as cwo

IN, LB, FT, PSI = 0.0254, 0.45359237, 0.3048, 6894.757293168361
ROW_ID = "aquaterra-aqc-cw-7375-bore"


@pytest.fixture(scope="module")
def row():
    return cwo.joint_row(ROW_ID)


def test_brochure_values_are_held_as_read(row):
    assert (row["pipe_od_in"], row["box_od_in"], row["drift_in"]) == (8.625, 13.78, 7.375)
    assert row["weight_lb_ft_approx"] == 50.0
    assert row["effective_joint_length_m"] == 12.0
    assert row["pressure_rating_psi"] == 10000.0
    assert (row["temperature_min_c"], row["temperature_max_c"]) == (-18.0, 121.0)
    assert row["part_number"] == "02517"
    assert row["citation"]["publisher"] == "Aquaterra Energy"
    assert row["citation"]["page"] == "page 2"
    assert all(t.startswith("not established: ") for t in row["gaps"].values())


def test_si_joint_converts_each_value(row):
    si = cwo.si_joint(row)
    assert si["pipe_od_m"] == pytest.approx(0.219075, rel=1e-12)
    assert si["box_od_m"] == pytest.approx(0.350012, rel=1e-12)
    assert si["drift_m"] == pytest.approx(0.187325, rel=1e-12)
    # 50 lb/ft = 50 x 0.45359237 / 0.3048 = 74.408 kg/m (approximate in the brochure)
    assert si["mass_kg_m_approx"] == pytest.approx(74.40819717847769, rel=1e-12)
    assert si["joint_mass_kg_approx"] == pytest.approx(12.0 * 50 * LB / FT, rel=1e-12)
    assert si["effective_joint_length_m"] == 12.0
    # 10,000 psi = 68.948 MPa
    assert si["pressure_rating_pa"] == pytest.approx(68947572.93168361, rel=1e-12)


def _copy(tmp_path, mutate):
    target = tmp_path / "db"
    shutil.copytree(cwo.DATABASE_DIR, target)
    data = json.loads((target / "data.json").read_text())
    mutate(data["records"][0])
    (target / "data.json").write_text(json.dumps(data))
    return target


@pytest.mark.parametrize("mutate", [
    lambda r: r.update(drift_in=8.625),          # drift exactly on the pipe OD
    lambda r: r.update(box_od_in=8.625),         # box exactly on the pipe OD
    lambda r: r.update(temperature_min_c=121.0),  # empty temperature range
    lambda r: r.update(citation_id="missing"),
    lambda r: r.update(pipe_od_in=0),
    lambda r: r.update(pipe_od_in=True),
    lambda r: r.update(pipe_od_in="8.625"),
    lambda r: r.pop("drift_in"),
    lambda r: r["gaps"].update(x="unknown"),
])
def test_loader_refuses_bad_rows(tmp_path, mutate):
    with pytest.raises(CatalogueValidationError):
        cwo.load_joints(_copy(tmp_path, mutate))


def test_loader_refuses_nan(tmp_path):
    target = _copy(tmp_path, lambda r: None)
    text = (target / "data.json").read_text().replace("13.78", "NaN")
    (target / "data.json").write_text(text)
    with pytest.raises(CatalogueValidationError):
        cwo.load_joints(target)


def test_loader_refuses_unreferenced_citation(tmp_path):
    target = _copy(tmp_path, lambda r: None)
    src = (target / "sources.yml").read_text()
    extra = src.split("citations:\n", 1)[1].replace("aquaterra-aqc-cw:", "unused-entry:")
    (target / "sources.yml").write_text(src + extra)
    with pytest.raises(CatalogueValidationError, match="unreferenced"):
        cwo.load_joints(target)


def test_unknown_row_id():
    with pytest.raises(KeyError):
        cwo.joint_row("no-such-row")


@pytest.mark.parametrize("bad", [True, np.bool_(True), math.nan, math.inf, None, 1 + 0j,
                                 "8.625", 0.0, -1.0])
@pytest.mark.parametrize("key", ["pipe_od_in", "box_od_in", "drift_in", "weight_lb_ft_approx",
                                 "effective_joint_length_m", "pressure_rating_psi"])
def test_si_joint_refuses_bad_values(row, key, bad):
    with pytest.raises(ValueError):
        cwo.si_joint({**row, key: bad})


def test_si_joint_refuses_missing_field(row):
    broken = dict(row)
    broken.pop("drift_in")
    with pytest.raises(ValueError, match="drift_in"):
        cwo.si_joint(broken)


def test_si_joint_diameter_order_on_the_edge(row):
    # Built from decimals the way a caller would: drift equal to the pipe OD is refused.
    with pytest.raises(ValueError, match="drift"):
        cwo.si_joint({**row, "drift_in": 0.1 * 86.25})
    with pytest.raises(ValueError, match="box"):
        cwo.si_joint({**row, "box_od_in": 0.1 * 86.25})
    # A rounding step below the pipe OD still counts as on it (rel_tol 1e-9).
    with pytest.raises(ValueError, match="drift"):
        cwo.si_joint({**row, "drift_in": 8.625 * (1 - 1e-12)})
    with pytest.raises(ValueError, match="box"):
        cwo.si_joint({**row, "box_od_in": 8.625 * (1 + 1e-12)})
    # Clearly inside the order is accepted.
    assert cwo.si_joint({**row, "drift_in": 8.6})["drift_m"] == pytest.approx(8.6 * IN)


def test_si_joint_accepts_numpy_integers(row):
    si = cwo.si_joint({**row, "pressure_rating_psi": np.int32(10000),
                       "effective_joint_length_m": np.int64(12)})
    assert si["pressure_rating_pa"] == pytest.approx(10000 * PSI, rel=1e-12)
    assert si["joint_mass_kg_approx"] == pytest.approx(12 * 50 * LB / FT, rel=1e-12)
