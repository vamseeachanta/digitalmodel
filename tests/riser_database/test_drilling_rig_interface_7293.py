"""Rig-interface rows for the drilling riser stack-ups, from the cited rig records (#7293).

Comparator: values are read here straight from
``data/drilling_rigs/udw_rig_fleet_external.yml`` and converted by hand with
the exact definitions 1 ft = 0.3048 m and 1 short ton = 2000 lb =
907.18474 kg (NIST SP 811, 2008, Appendix B.9 and footnote 22). The
module's conversion table is not used.
"""

import datetime
from copy import deepcopy
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.riser_database import drilling_rig_interface as rigs

ROOT = Path(__file__).resolve().parents[2]
RIG_FILE = ROOT / "data/drilling_rigs/udw_rig_fleet_external.yml"


def _source_rigs():
    return yaml.safe_load(RIG_FILE.read_text(encoding="utf-8"))["rigs"]


def test_one_interface_row_per_cited_rig_in_source_order():
    names = [r["name"]["value"] for r in _source_rigs()]
    rows = rigs.load_rig_interfaces()
    assert [row["rig"] for row in rows] == names
    assert len(rows) == 9


def test_titan_row_by_hand():
    titan = rigs.rig_interface("Deepwater Titan")
    assert titan["rig_type"] == "drillships"
    assert titan["water_depth_outfitted_ft"] == 8000
    assert titan["water_depth_outfitted_m"] == pytest.approx(2438.4, abs=1e-9)
    assert titan["water_depth_designed_m"] == pytest.approx(3657.6, abs=1e-9)
    # Two six-ram 20,000 psi stacks (S4).
    assert titan["bop_max_rating_psi"] == 20000
    assert titan["bop_stack_count"] == 2
    assert titan["hookload_short_tons"] == 1700
    assert titan["hookload_mass_kg"] == pytest.approx(1700 * 907.18474, rel=1e-12)
    assert titan["sources"]["water_depth_outfitted_ft"] == "S4"
    assert titan["sources"]["hookload_short_tons"] == "S1"


def test_atlas_mixed_stacks_take_the_highest_rating_and_count_both():
    atlas = rigs.rig_interface("Deepwater Atlas")
    assert atlas["bop_max_rating_psi"] == 20000
    assert atlas["bop_stack_count"] == 2  # one 20K and one 15K stack (S3)


def test_every_converted_value_matches_the_source_by_hand():
    for source, row in zip(_source_rigs(), rigs.load_rig_interfaces()):
        for key in ("designed", "outfitted"):
            ft = source[f"water_depth_{key}_ft"]["value"]
            assert row[f"water_depth_{key}_m"] == pytest.approx(ft * 0.3048, abs=1e-9)
        tons = source["hookload_short_tons"]["value"]
        assert row["hookload_mass_kg"] == pytest.approx(tons * 2000 * 0.45359237, rel=1e-12)
        stacks = source["bop_stacks"]["value"]
        assert row["bop_max_rating_psi"] == max(s["rating_psi"] for s in stacks)
        assert row["bop_stack_count"] == sum(s["count"] for s in stacks)


def test_riser_side_items_are_not_established():
    # Riser joints and tensioners now come from udw_rig_riser_systems.yml
    # (test_drilling_rig_riser_systems_7293.py); these three remain gaps.
    for row in rigs.load_rig_interfaces():
        assert set(row["gaps"]) == {"buoyancy_modules", "lmrp_mass", "mud_density"}
        for item in row["gaps"]:
            assert row["gaps"][item].startswith("not established")


def test_outfitted_water_depth_range_covers_the_cited_rows_only():
    span = rigs.outfitted_water_depth_range_m()
    # Titan and Atlas are outfitted to 8,000 ft; the seven others to 10,000 ft.
    assert span["min_m"] == pytest.approx(8000 * 0.3048, abs=1e-9)
    assert span["max_m"] == pytest.approx(10000 * 0.3048, abs=1e-9)
    assert span["rig_count"] == 9
    assert "not a census" in span["limit"]


def test_unknown_rig_is_refused():
    with pytest.raises(ValueError, match="no rig"):
        rigs.rig_interface("missing")


def test_rig_without_a_hookload_value_is_refused(tmp_path):
    data = yaml.safe_load(RIG_FILE.read_text(encoding="utf-8"))
    data["rigs"][0]["hookload_short_tons"]["value"] = None
    path = tmp_path / "rigs.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="hookload_short_tons"):
        rigs.load_rig_interfaces(path)


NUMERIC_FIELDS = ("water_depth_designed_ft", "water_depth_outfitted_ft", "hookload_short_tons")


def _write(tmp_path, data):
    path = tmp_path / "rigs.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return path


@pytest.mark.parametrize("field", NUMERIC_FIELDS)
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), float("-inf")])
@pytest.mark.parametrize("index", [0, 8])
def test_non_finite_value_in_the_file_is_refused(tmp_path, field, bad, index):
    # #7667 after-merge read: `value <= 0` is False for NaN and +inf.
    data = yaml.safe_load(RIG_FILE.read_text(encoding="utf-8"))
    data["rigs"][index][field]["value"] = bad
    path = _write(tmp_path, data)
    with pytest.raises(ValueError, match=field):
        rigs.load_rig_interfaces(path)


def test_span_refuses_a_nan_depth_in_the_last_row(tmp_path):
    # min() and max() skip a NaN after the first item, so the span read
    # 2438.4 m to 3048.0 m "over 9 rigs" with the last rig's depth unknown.
    data = yaml.safe_load(RIG_FILE.read_text(encoding="utf-8"))
    data["rigs"][-1]["water_depth_outfitted_ft"]["value"] = float("nan")
    with pytest.raises(ValueError, match="water_depth_outfitted_ft"):
        rigs.outfitted_water_depth_range_m(_write(tmp_path, data))


@pytest.mark.parametrize("field", NUMERIC_FIELDS)
def test_fully_missing_field_is_refused(tmp_path, field):
    data = yaml.safe_load(RIG_FILE.read_text(encoding="utf-8"))
    for rig in data["rigs"]:
        rig.pop(field)
    with pytest.raises(ValueError, match=field):
        rigs.load_rig_interfaces(_write(tmp_path, data))


@pytest.mark.parametrize("bad", [
    0, -0.0, -8000, True, np.bool_(True), "8000", "8,000", complex(8000, 0),
    np.timedelta64(8000), np.datetime64("2026-01-01"), datetime.timedelta(days=1),
    datetime.date(2026, 1, 1), np.ma.masked, np.float64("nan"), np.float32("inf"),
], ids=repr)
@pytest.mark.parametrize("field", NUMERIC_FIELDS)
def test_value_outside_the_domain_is_refused(field, bad):
    rig = deepcopy(_source_rigs()[0])
    rig[field]["value"] = bad
    with pytest.raises(ValueError, match=field):
        rigs._row(rig)


@pytest.mark.parametrize("good", [np.int64(8000), np.int32(8000), np.float64(8000.0), 8000.0])
def test_numpy_and_float_depths_are_accepted(good):
    rig = deepcopy(_source_rigs()[0])
    rig["water_depth_outfitted_ft"]["value"] = good
    row = rigs._row(rig)
    assert row["water_depth_outfitted_m"] == pytest.approx(2438.4, abs=1e-9)
    assert type(row["water_depth_outfitted_m"]) is float


@pytest.mark.parametrize("count", [0, -1, 1.5, True])
def test_only_existing_stacks_set_rating(count):
    rig = _source_rigs()[0]
    rig["bop_stacks"]["value"] = [{"rating_psi": 15000, "count": 1},
                                  {"rating_psi": 20000, "count": count}]
    with pytest.raises(ValueError, match="count"):
        rigs._row(rig)
