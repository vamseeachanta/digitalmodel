"""Rig-interface rows for the drilling riser stack-ups, from the cited rig records (#7293).

Comparator: values are read here straight from
``data/drilling_rigs/udw_rig_fleet_external.yml`` and converted by hand with
the exact definitions 1 ft = 0.3048 m and 1 short ton = 2000 lb =
907.18474 kg (NIST SP 811, 2008, Appendix B.9). The module's conversion
table is not used.
"""

from pathlib import Path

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
    for row in rigs.load_rig_interfaces():
        for item in ("riser_joint_types", "buoyancy_modules", "tensioner_capacity",
                     "lmrp_mass", "mud_density"):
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
