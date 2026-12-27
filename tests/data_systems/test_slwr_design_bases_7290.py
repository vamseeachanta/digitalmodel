"""Published steel lazy-wave riser design bases (#7290).

Source: Chen, Karuppanan, Perumal, Ovinis, Lim and Vijaya Kumar, "A Novel Steel
Lazy Wave Riser Configuration for Ultra-Deepwater", Civil Engineering Journal
11(1) (2025), doi:10.28991/CEJ-2025-011-01-03, CC BY 4.0, read on 26 Dec 2026
from the Birmingham City University open-access copy (eprint 16482).
Table 1 and Table 2 and the section 2 text are on page 35, Table 3 and the
line lengths of section 3.1 on page 36, the hang-off angle of section 4.2 on
page 39. Values are SI as printed.
"""
from __future__ import annotations

import copy
import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_slwr_design_bases,
)

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "data" / "slwr_design_bases"


def rows():
    return {r["id"]: r for r in load_slwr_design_bases(DATA) if r["id"].startswith("chen")}


def test_semisub_3000_m_rows_hold_the_printed_tables():
    got = rows()
    assert set(got) == {"chen-2025-semisub-3000m-slwr", "chen-2025-semisub-3000m-sslwr"}
    for row in got.values():
        assert row["host_type"] == "semisubmersible"
        assert row["water_depth_m"] == 3000.0
        assert row["hang_off_angle_from_vertical_deg"] == 7.0
        pipe = row["pipe"]  # Table 1
        assert (pipe["nominal_size_in"], pipe["od_m"], pipe["id_m"]) == (10.0, 0.356, 0.256)
        assert pipe["mass_te_per_m"] == 0.184
        assert pipe["smys_mpa"] == 448.0
        assert pipe["allowable_tension_kn"] == 5000.0
        assert pipe["minimum_bend_radius_m"] == 3.675
        assert pipe["bending_stiffness_printed"] == "124.869"
        assert pipe["bending_stiffness_kn_m2"] is None
        joint = row["flex_joint"]  # Table 3
        assert (joint["diameter_m"], joint["mass_te_per_m"]) == (0.305, 0.175)
        assert (joint["bending_stiffness_kn_m2"], joint["axial_stiffness_kn_per_m"]) == (4.65e4, 4.73e6)
        assert (joint["poisson_ratio"], joint["added_mass_normal"]) == (0.3, 1.0)
        assert row["line_length_m"] == 5102.0  # section 3.1: SLWR and SSLWR
        assert row["current_speed_range_m_s"] == [0.5, 2.0]
        assert row["current_direction_range_deg"] == [0.0, 180.0]
        assert row["citation"]["catalogue_number"].startswith("doi:10.28991/CEJ-2025-011-01-03")
    buoys = got["chen-2025-semisub-3000m-sslwr"]["buoys"]  # Table 2
    assert buoys == [
        {"name": "large", "role": "upper", "od_m": 0.77, "id_m": 0.248, "mass_te_per_m": 0.12},
        {"name": "small", "role": "lower", "od_m": 0.679, "id_m": 0.248, "mass_te_per_m": 0.096},
    ]
    assert got["chen-2025-semisub-3000m-slwr"]["buoys"] is None


def test_gaps_name_what_the_paper_does_not_establish():
    for row in rows().values():
        text = " ".join(row["gaps"])
        for phrase in ("wall thickness", "bending stiffness", "buoy inner diameter", "3.75 m",
                       "touchdown soil"):
            assert phrase in text, phrase
    assert any("which buoy" in g for g in rows()["chen-2025-semisub-3000m-slwr"]["gaps"])


def _copy(tmp_path, mutate):
    target = tmp_path / "slwr_design_bases"
    shutil.copytree(DATA, target)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    mutate(data)
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    return target


@pytest.mark.parametrize("mutate, message", [
    (lambda d: d["records"][0]["pipe"].update(id_m=0.4), "ID must be less than OD"),
    (lambda d: d["records"][1]["buoys"][0].update(id_m=0.9), "ID must be less than OD"),
    (lambda d: d["records"][0].update(current_speed_range_m_s=[2.0, 0.5]), "range"),
    (lambda d: d["records"][0].update(hang_off_angle_from_vertical_deg=95.0), "validation failed"),
    (lambda d: d["records"][0].pop("gaps"), "validation failed"),
])
def test_refuses_inconsistent_rows(tmp_path, mutate, message):
    with pytest.raises(CatalogueValidationError, match=message):
        load_slwr_design_bases(_copy(tmp_path, mutate))


def test_original_is_not_changed_by_a_copy(tmp_path):
    before = copy.deepcopy(rows())
    _copy(tmp_path, lambda d: d["records"][0].update(water_depth_m=1.0))
    assert rows() == before


def test_readme_keeps_the_flex_joint_axial_stiffness_as_printed():
    """Table 3 (p. 36) prints 'Axial Stiffness 4.73 x 10^6 kN/m'. EA is E (kN/m2)
    times A (m2), a force in kN, so the README shall not call the kN/m value EA
    (after-merge read of #8306)."""
    text = " ".join((DATA / "README.md").read_text(encoding="utf-8").split())
    assert "axial stiffness 4.73e6 kN/m, as printed" in text
    assert "EA 4.73e6" not in text
    for row in rows().values():
        assert row["flex_joint"]["axial_stiffness_kn_per_m"] == 4.73e6
