"""Marine riser and riser tensioner rows per cited drillship (#7293).

Comparator: the expected numbers are read by hand from the spec-sheet row
text kept in ``data/drilling_rigs/udw_rig_riser_systems.yml`` (``as_published``,
sheets S3 to S5 retrieved 2026-12-26). Conversions use the exact definitions
1 lb = 0.45359237 kg and g_n = 9.80665 m/s^2 (NIST SP 811, 2008, Appendix B.9
and footnote 22), so 1 lbf = 4.4482216152605 N; 1 kip = 1000 lbf and
1 short ton-force = 2000 lbf.
"""

import re
from pathlib import Path

import pytest
import yaml

from digitalmodel.riser_database import drilling_rig_interface as rigs

ROOT = Path(__file__).resolve().parents[2]
SYSTEMS = ROOT / "data/drilling_rigs/udw_rig_riser_systems.yml"
N_PER_LBF = 0.45359237 * 9.80665


def _number(text):
    return float(text.replace(",", ""))


def test_every_rig_row_carries_its_riser_and_tensioners():
    rows = rigs.load_rig_interfaces()
    assert len(rows) == 9
    for row in rows:
        assert row["marine_riser"]["od_in"] == 21
        assert row["riser_tensioners"]["count"] == 8
        assert row["sources"]["riser_tensioners"] in {"S3", "S4", "S5"}
        assert "tensioner_capacity" not in row["gaps"]
        assert "riser_joint_types" not in row["gaps"]
        for item in ("buoyancy_modules", "lmrp_mass", "mud_density"):
            assert row["gaps"][item].startswith("not established")


def test_titan_tensioners_by_hand():
    # S4: "4,000 kips combined capacity using eight (8) NOV WRT-250-D50PL dual
    # riser tensioners rated at 125 st (113 mt) each, 50 ft. (15.2 m) Stroke"
    t = rigs.rig_interface("Deepwater Titan")["riser_tensioners"]
    assert t["combined_capacity_kips"] == 4000
    assert t["combined_capacity_kN"] == pytest.approx(4000 * 4.4482216152605, rel=1e-12)  # 17,792.886 kN
    assert t["rating_each_kips"] == 250  # 125 st x 2 kips/st
    assert t["stroke_m"] == pytest.approx(15.24, abs=1e-12)
    assert t["combined_over_count_times_rating"] == pytest.approx(2.0, rel=1e-12)


def test_poseidon_short_tons_and_invictus_wireline_stroke():
    p = rigs.rig_interface("Deepwater Poseidon")
    assert p["riser_tensioners"]["combined_capacity_kips"] == 4000  # 2,000 st
    assert p["marine_riser"]["joint_length_m"] == pytest.approx(75 * 0.3048, abs=1e-12)
    assert p["marine_riser"]["kill_choke_rating_psi"] == 15000
    inv = rigs.rig_interface("Deepwater Invictus")
    assert inv["riser_tensioners"]["stroke_ft"] == 12.5
    assert inv["riser_tensioners"]["max_stroke_ft"] == 50
    assert inv["marine_riser"]["joint_rating_st"] == 1750


def test_numbers_are_the_ones_printed_in_the_row_text():
    data = yaml.safe_load(SYSTEMS.read_text(encoding="utf-8"))
    for rec in data["rigs"]:
        t = rec["riser_tensioners"]
        text = t["as_published"]
        combined = re.search(r"([\d,]+) (kips|st)\b[^,]*?(?:combined| \(1,814 mt\))", text) or \
            re.search(r"Total capacity ([\d,]+) (st)", text)
        assert (_number(combined.group(1)), combined.group(2)) == (
            t["combined_capacity"]["value"], t["combined_capacity"]["unit"]), rec["rig"]
        each = re.search(r"([\d,]+) (st|kips)(?: \(113 mt\))?\.? each", text)
        assert (_number(each.group(1)), each.group(2)) == (
            t["rating_each"]["value"], t["rating_each"]["unit"]), rec["rig"]
        assert f"{t['stroke_ft']:g} ft" in text, rec["rig"]
        riser = rec["marine_riser"]["as_published"]
        assert '21"' in riser
        if rec["marine_riser"]["joint_length_ft"] is not None:
            assert "75 ft" in riser


def test_combined_capacity_is_twice_count_times_rating_on_every_sheet():
    for row in rigs.load_rig_interfaces():
        t = row["riser_tensioners"]
        assert t["combined_capacity_kips"] == pytest.approx(
            2 * t["count"] * t["rating_each_kips"], rel=1e-12), row["rig"]


def test_rig_names_match_the_fleet_file(tmp_path):
    data = yaml.safe_load(SYSTEMS.read_text(encoding="utf-8"))
    data["rigs"][0]["rig"] = "Deepwater Missing"
    path = tmp_path / "systems.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="Deepwater Titan"):
        rigs.load_rig_interfaces(systems_path=path)


@pytest.mark.parametrize("unit", ["kN", "lbf", None])
def test_unknown_capacity_unit_is_refused(tmp_path, unit):
    data = yaml.safe_load(SYSTEMS.read_text(encoding="utf-8"))
    data["rigs"][0]["riser_tensioners"]["combined_capacity"]["unit"] = unit
    path = tmp_path / "systems.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="unit"):
        rigs.load_rig_interfaces(systems_path=path)


@pytest.mark.parametrize("bad", [0, -125, float("nan"), "125", True, None])
def test_bad_rating_is_refused(tmp_path, bad):
    data = yaml.safe_load(SYSTEMS.read_text(encoding="utf-8"))
    data["rigs"][1]["riser_tensioners"]["rating_each"]["value"] = bad
    path = tmp_path / "systems.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="rating_each"):
        rigs.load_rig_interfaces(systems_path=path)


@pytest.mark.parametrize("count", [8.5, 0.5, 0, True])
def test_count_must_be_a_positive_integer(tmp_path, count):
    data = yaml.safe_load(SYSTEMS.read_text(encoding="utf-8"))
    data["rigs"][0]["riser_tensioners"]["count"] = count
    path = tmp_path / "systems.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="count"):
        rigs.load_rig_interfaces(systems_path=path)


def test_duplicate_cannot_mask_invalid_rating(tmp_path):
    from copy import deepcopy

    data = yaml.safe_load(SYSTEMS.read_text(encoding="utf-8"))
    data["rigs"].append(deepcopy(data["rigs"][0]))
    data["rigs"][0]["riser_tensioners"]["rating_each"]["value"] = 0
    path = tmp_path / "systems.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="duplicate"):
        rigs.load_rig_interfaces(systems_path=path)


@pytest.mark.parametrize("time", ["12:30", "12:30:05.5"])
def test_unquoted_time_is_not_a_rating(tmp_path, time):
    path = tmp_path / "systems.yml"
    text = SYSTEMS.read_text(encoding="utf-8")
    path.write_text(text.replace("rating_each: {value: 125", f"rating_each: {{value: {time}", 1),
                    encoding="utf-8")
    with pytest.raises(ValueError, match="rating_each"):
        rigs.load_rig_interfaces(systems_path=path)


def test_nominal_bop_bore_is_distinct_from_clearance():
    fleet = yaml.safe_load(rigs.RIG_FILE.read_text(encoding="utf-8"))
    stacks = [row["bop_stacks"] for row in fleet["rigs"]]
    assert {s["source_key"] for s in stacks} == {"S3", "S4", "S5"}
    assert all('18-3/4"' in s["as_published"] for s in stacks)
    assert "18.75 in nominal BOP bore" in rigs.__doc__
    assert "clearance is not established" in rigs.__doc__
