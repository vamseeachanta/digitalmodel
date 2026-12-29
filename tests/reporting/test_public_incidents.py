"""Public case boundaries and coverage for all module pages, offline."""

import hashlib
import json
from datetime import datetime, timedelta
from html import escape
from types import SimpleNamespace

import numpy as np
import pytest
import yaml

from digitalmodel.reporting.public_incidents import SNAPSHOT, public_incident_record
from scripts.reusable import hse_incidents
from scripts.reusable.hse_incidents import BSEE, PHMSA, REPORTS, check_coverage

# Independent selections from the public equipment CSV at 13b6c3734ce6.
# The first two lines are newest, the last two highest-ranked among the rest.
CASES = {
    "mooring_analysis": ("mooring_station_keeping", 6, [950, 949, 945, 948]),
    "drilling_riser": ("riser_disconnect", 10, [950, 948, 981, 989]),
    "subsea_pipeline": ("pipeline_damage", 28, [978, 977, 960, 976]),
    "well_barriers": ("well_control", 68, [1069, 1067, 1053, 1028]),
    "jumper_installation": ("lifting_rigging", 341, [943, 942, 778, 723]),
}


def test_october_case_notes_use_the_archived_bsee_file():
    # reports/hse/incinv-manifest.json at worldenergydata 13b6c3734ce6.
    evidence = REPORTS / "bsee-2026-10-22" / "mv_acc_investigations.txt"
    assert hashlib.sha256(evidence.read_bytes()).hexdigest() == (
        "d11cbe0f72b393a976c1e3d58838031c7ecb8060fff9cabd9a7b4f3d4c8e5016"
    )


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
    assert "%" not in section and " per " not in section.lower()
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
        "fatality, then capsize, blowout or explosion, then fire",
        "lost time or required evacuation",
        "pollution, spill, H2S or gas release",
        "injury or RW/JT",
        "damage over $25,000",
        "other events last",
        "Newer events break ties",
        "distinct source records",
        "Sources not held",
        "Check in this module",
        "without a cause field",
    ):
        assert phrase in section
    if module == "subsea_pipeline":
        assert "curated Kaggle copy" in section
        assert "uniform wall thickness" in section
        assert "local defects" in section
        assert (
            "<td>External corrosion</td><td>5</td>" in section
            and "Incorrect operation / incorrect valve position" in section
        )


@pytest.mark.parametrize(
    "field", ["event", "place", "cause", "company", "operator", "contractor", "vessel"]
)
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


def _row(key, equipment, modes, subclass="not_stated", text="", source=BSEE):
    return SimpleNamespace(
        source_id=source,
        source_record_id=key,
        equipment_class=equipment,
        equipment_subclass=subclass,
        failure_modes=modes,
        event_text=text,
    )


def test_disconnects_cross_classes_and_count_each_investigation_once():
    rows = [
        _row("GC 683", "mooring_line", "loss_of_station;unplanned_disconnect"),
        _row("MC 300", "mooring_line", "unplanned_disconnect;loss_of_station"),
        _row("MC 538", "riser", "loss_of_well_control;unplanned_disconnect"),
        _row("MC 538", "wellhead_conductor", "unplanned_disconnect"),
        _row("MC 471", "riser", "not_classified"),
    ]
    matches = hse_incidents.select_pilots(rows)["riser_disconnect"]
    assert matches == [rows[0], rows[1], rows[2]]


def test_production_riser_exclusion_applies_to_the_whole_record():
    rows = [
        _row("GC 202", "mooring_line", "unplanned_disconnect"),
        _row("GC 202", "riser", "unplanned_disconnect", "production_riser"),
        _row("MC 822", "riser", "unplanned_disconnect", "drilling_riser"),
    ]
    assert hse_incidents.select_pilots(rows)["riser_disconnect"] == [rows[2]]
    section = public_incident_record("drilling_riser")
    assert "records matched</strong> for riser disconnect events" in section
    assert "does not always state whether a disconnect was planned" in section
    assert "unplanned" not in section
    assert "excludes production risers" in section
    assert "2025-03-28</td><td>MC 300" in section
    assert "2013-04-03</td><td>GC 683" in section


def test_other_modes_require_evidence_and_deduplicate_across_classes():
    rows = [
        _row(
            "GC 248", "mooring_line", "collision", text="Anchor Contact with Wellhead"
        ),
        _row("drift", "riser", "loss_of_station"),
        _row("HI 110", "jack_up", "not_classified", text="lift boat damages pipeline"),
        _row("HI 110", "pipeline", "not_classified", text="lift boat damages pipeline"),
        _row("PL 23", "riser", "loss_of_containment", "flowline_jumper"),
        _row("HI 110", "pipeline", "loss_of_containment", "offshore", source=PHMSA),
        _row("land", "pipeline", "fire", "onshore", source=PHMSA),
        _row("kick", "fpso_topsides", "fire;loss_of_well_control"),
        _row("casing", "wellhead_conductor", "structural_damage"),
        _row("load", "riser", "dropped_object"),
        _row("load", "lifting_rigging", "dropped_object;lifting_event"),
        _row(
            "GB 667",
            "lifting_rigging",
            "dropped_object;loss_of_containment",
            text="Pollution - 80 bbls SBM lost overboard",
        ),
        _row(
            "GB 72", "lifting_rigging", "lifting_event", text="Open hole on crane deck."
        ),
    ]
    groups = hse_incidents.select_pilots(rows)
    assert groups["mooring_station_keeping"] == [rows[1]]
    assert groups["pipeline_damage"] == [rows[2], rows[5]]
    assert groups["well_control"] == [rows[7]]
    assert groups["lifting_rigging"] == [rows[9]]


@pytest.mark.parametrize(
    "module, latest",
    [
        ("well_barriers", "2017-11-12"),
        ("subsea_pipeline", "2022-06-08"),
    ],
)
def test_old_matches_explain_the_gap(module, latest):
    sentence = (
        f"The source has no matching entry after {latest}, "
        "but this does not show that no further events occurred."
    )
    assert sentence in public_incident_record(module)
    assert "no matching entry after" not in public_incident_record("drilling_riser")


@pytest.mark.parametrize(
    "module, count, event, report",
    [
        ("well_barriers", 68, "20 April 2010 in block MC 252", "dwhfinal.pdf"),
        (
            "well_barriers",
            68,
            "23 July 2013 in block ST 220",
            "st-220-panel-report9-8-2015.pdf",
        ),
        (
            "subsea_pipeline",
            28,
            "11 May 2016 in block GC 248",
            "bsee-releases-panel-investigation-2",
        ),
    ],
)
def test_investigated_gaps_beside_count_only_for_reviewed_table(
    tmp_path, module, count, event, report
):
    section = public_incident_record(module)
    intro, tables = section.split("<table>", 1)
    assert f"{count} records matched" in intro
    assert event in intro
    assert report in intro
    assert event not in tables
    for other in CASES.keys() - {module}:
        assert event not in public_incident_record(other)
    if module == "well_barriers":
        assert (
            "The well-control count uses the BSEE list retrieved on 19 December 2026."
            in intro
        )
    if report == "dwhfinal.pdf":
        assert "BSEE list" in intro and "investigated separately" in intro
        assert "BOEMRE, 2011" in intro
        assert (
            "Report Regarding the Causes of the April 20, 2010 … Well Blowout"
            in intro
        )

    data = json.loads(SNAPSHOT.read_bytes())
    data["table_sha256"] = "0" * 64
    changed = tmp_path / "refreshed.json"
    changed.write_text(json.dumps(data), encoding="utf-8")
    assert event not in public_incident_record(module, changed)


def test_refresh_updates_the_reviewed_table_without_changing_reasons():
    data = hse_incidents.Snapshot.model_validate_json(SNAPSHOT.read_bytes())
    table = hse_incidents.RELEVANCE.read_text(encoding="utf-8")
    stale = table.replace("records_matched: 10\n", "records_matched: 999\n")
    assert stale != table
    assert hse_incidents.refresh_counts(stale, data) == table


def test_single_record_uses_singular(tmp_path):
    data = json.loads(SNAPSHOT.read_bytes())
    group = data["modes"]["well_control"]
    group["matched"][BSEE] = 1
    group["newest"] = group["newest"][:1]
    group["most_severe"] = []
    group["first_date"] = group["last_date"]
    path = tmp_path / "one.json"
    path.write_text(json.dumps(data), encoding="utf-8")
    assert "1 record matched</strong>" in public_incident_record("well_barriers", path)


@pytest.mark.parametrize("action", ["check", "refresh"])
@pytest.mark.parametrize("missing", [False, True], ids=["typo", "missing-column"])
def test_bad_mode_cannot_turn_pipeline_data_into_a_gap(tmp_path, action, missing):
    rows = yaml.safe_load(hse_incidents.RELEVANCE.read_bytes())
    if missing:
        for row in rows:
            del row["failure_mode"]
        error = "missing failure_mode"
    else:
        row = next(r for r in rows if r["module"] == "pipe_capacity")
        row.update(failure_mode="pipeline_damge", sources_held=[], records_matched=0)
        error = "unknown failure mode.*pipeline_damge"
    text = yaml.safe_dump(rows)
    path = tmp_path / "relevance.yml"
    path.write_text(text, encoding="utf-8")
    data = hse_incidents.Snapshot.model_validate_json(SNAPSHOT.read_bytes())
    with pytest.raises(ValueError, match=error):
        if action == "check":
            check_coverage(table=path)
        else:
            hse_incidents.refresh_counts(text, data)


def test_coverage_requires_a_reason_and_count_column(monkeypatch):
    rows = yaml.safe_load(hse_incidents.RELEVANCE.read_bytes())
    monkeypatch.setattr(yaml, "safe_load", lambda _: rows)
    reason = rows[0]["reason"]
    rows[0]["reason"] = None
    with pytest.raises(ValueError, match="one line of reasoning"):
        check_coverage()
    rows[0]["reason"] = reason
    for row in rows:
        del row["records_matched"]
    with pytest.raises(ValueError, match="records_matched"):
        check_coverage()


def test_coverage_accepts_integer_counts_only(monkeypatch):
    rows = yaml.safe_load(hse_incidents.RELEVANCE.read_bytes())
    monkeypatch.setattr(yaml, "safe_load", lambda _: rows)
    row = next(r for r in rows if r["module"] == "pipe_capacity")
    expected = check_coverage()
    row["records_matched"] = np.int32(row["records_matched"])
    assert check_coverage() == expected
    for value in (
        False,
        np.bool_(False),
        None,
        np.ma.masked,
        np.ma.array(0, mask=True),
        np.nan,
        np.inf,
        -1,
        0.0,
        0j,
        "0",
        "bad",
        timedelta(0),
        datetime(2020, 1, 1),
        np.timedelta64(0, "D"),
        np.datetime64("NaT"),
    ):
        rows[0]["records_matched"] = value
        with pytest.raises((TypeError, ValueError), match="records_matched"):
            check_coverage()
