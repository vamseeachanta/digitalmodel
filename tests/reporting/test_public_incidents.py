"""Public case boundaries and coverage for all module pages, offline."""

import json
from html import escape

import pytest

from digitalmodel.reporting.public_incidents import SNAPSHOT, public_incident_record
from scripts.reusable.hse_incidents import REPORTS, check_coverage

# Independent selections from the public equipment CSV at 13b6c3734ce6.
# The first two lines are newest, the last two highest-ranked among the rest.
CASES = {
    "mooring_analysis": ("mooring_station_keeping", 7, [950, 949, 945, 948]),
    "drilling_riser": ("riser_disconnect", 9, [989, 988, 981, 986]),
    "subsea_pipeline": ("pipeline_damage", 28, [978, 977, 960, 976]),
    "well_barriers": ("well_control", 68, [1069, 1067, 1053, 1028]),
    "jumper_installation": ("lifting_rigging", 343, [943, 942, 778, 723]),
}


def test_every_module_page_has_one_consistent_row():
    yes, no, missing = check_coverage()
    assert yes + no == len(list((REPORTS / "modules").rglob("*.html")))
    assert 0 <= missing <= yes


@pytest.mark.parametrize("module", CASES)
def test_published_records_match_snapshot(module):
    data = json.loads(SNAPSHOT.read_bytes())
    mode, total, lines = CASES[module]
    group = data["modes"][mode]
    html = (REPORTS / "modules" / module / "index.html").read_text(encoding="utf-8")
    assert html.count('<section id="public-incident-record">') == 1
    section = html.split('<section id="public-incident-record">')[1].split(
        "</section>"
    )[0]
    assert public_incident_record(module) in html
    assert sum(group["matched"].values()) == total
    assert f"{total} records matched" in section
    assert f"{group['first_date']} to {group['last_date']}" in section
    for key, matched in group["matched"].items():
        src = data["sources"][key]
        assert f"<td>{src['first_date']} to {src['last_date']}</td>" in section
        assert (
            f"<td>{src['records_read']}</td><td>{matched}</td><td>{src['retrieved']}</td>"
            in section
        )
        assert src["url"] in section
    assert [r["line"] for r in group["newest"] + group["most_severe"]] == lines
    for label, category in (("Newest", "newest"), ("Most severe", "most_severe")):
        for r in group[category]:
            selection = f"{label} (fire)" if r.get("fire") else label
            assert (
                f"<td>{selection}</td><td>{r['date']}</td><td>{r['place']}</td>"
                f"<td>{escape(r['event'])}</td>"
            ) in section
            assert f'#L{r["line"]}"' in section
    for phrase in (
        "Public incident record",
        "lower bound",
        "not a rate",
        "Sources not held",
        "Check in this module",
        "without a cause field",
    ):
        assert phrase in section
    if module == "subsea_pipeline":
        assert (
            "<td>External corrosion</td><td>5</td>" in section
            and "Incorrect operation / incorrect valve position" in section
        )


@pytest.mark.parametrize("field", ["event", "place", "cause", "operator"])
def test_forbidden_name_fails_before_rendering(tmp_path, field):
    data = json.loads(SNAPSHOT.read_bytes())
    row = data["modes"]["lifting_rigging"]["most_severe"][0]
    row[field] = "Crane - Synthetic Name"  # Fictional name after a valid event.
    path = tmp_path / "case.json"
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(ValueError):
        public_incident_record("jumper_installation", path)


def test_empty_selection_shows_the_gap(tmp_path):
    data = json.loads(SNAPSHOT.read_bytes())
    data["modes"]["well_control"] = {"matched": {"bsee_incident_investigations": 0}}
    path = tmp_path / "empty.json"
    path.write_text(json.dumps(data), encoding="utf-8")
    section = public_incident_record("well_barriers", path)
    assert "No records matched" in section
    assert "Most severe" not in section
