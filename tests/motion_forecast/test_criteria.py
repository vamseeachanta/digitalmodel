"""Criteria loader/validation tests (digitalmodel #1359)."""

import pytest

from digitalmodel.motion_forecast.criteria import Criterion, load_criteria


def test_defaults_load_and_are_valid():
    crits = load_criteria()
    assert {"crane_lift", "gangway_transfer", "helideck_landing"} <= set(crits)
    crane = crits["crane_lift"]
    assert crane.governing == "crane_tip_vertical_velocity"
    assert 0.0 < crane.caution <= crane.limit
    assert crane.warning_factor == pytest.approx(crane.caution / crane.limit)
    assert len(crane.poi_offset) == 3


def test_load_from_path(tmp_path):
    p = tmp_path / "c.yml"
    p.write_text(
        "criteria:\n"
        "  lift:\n"
        "    label: L\n"
        "    governing: crane_tip_vertical_velocity\n"
        "    caution: 0.2\n"
        "    limit: 0.4\n"
        "    unit: m/s\n"
        "    poi_offset: [10, 0, 0]\n"
    )
    crits = load_criteria(str(p))
    assert crits["lift"].limit == 0.4
    assert crits["lift"].alpha == 1.0  # default


def _write(tmp_path, body):
    p = tmp_path / "bad.yml"
    p.write_text(body)
    return str(p)


def test_rejects_caution_above_limit(tmp_path):
    body = ("criteria:\n  x:\n    label: X\n    governing: crane_tip_vertical_velocity\n"  # identifier-gate: example
            "    caution: 0.6\n    limit: 0.4\n    unit: m/s\n    poi_offset: [0,0,0]\n")
    with pytest.raises(ValueError, match="caution"):
        load_criteria(_write(tmp_path, body))


def test_rejects_unknown_governing(tmp_path):
    body = ("criteria:\n  x:\n    label: X\n    governing: bogus\n"  # identifier-gate: example
            "    caution: 0.2\n    limit: 0.4\n    unit: m/s\n    poi_offset: [0,0,0]\n")
    with pytest.raises(ValueError, match="unknown governing"):
        load_criteria(_write(tmp_path, body))


def test_rejects_empty(tmp_path):
    with pytest.raises(ValueError, match="non-empty"):
        load_criteria(_write(tmp_path, "criteria: {}\n"))


def test_rejects_nonpositive_caution(tmp_path):
    body = ("criteria:\n  x:\n    label: X\n    governing: crane_tip_vertical_velocity\n"  # identifier-gate: example
            "    caution: 0.0\n    limit: 0.4\n    unit: m/s\n    poi_offset: [0,0,0]\n")
    with pytest.raises(ValueError, match="caution"):
        load_criteria(_write(tmp_path, body))


def test_rejects_missing_key(tmp_path):
    body = ("criteria:\n  x:\n    label: X\n    governing: crane_tip_vertical_velocity\n"  # identifier-gate: example
            "    caution: 0.2\n    unit: m/s\n    poi_offset: [0,0,0]\n")  # no limit
    with pytest.raises(ValueError, match="malformed"):
        load_criteria(_write(tmp_path, body))


@pytest.mark.parametrize(("field", "value"), [
    ("limit", "true"), ("limit", ".inf"), ("caution", "'0.2'"),
    ("alpha", "false"), ("alpha", ".nan"), ("poi_offset", "[0, .inf, 0]"),
    ("poi_offset", "[false, 0, 0]"), ("poi_offset", "'123'"),
])
def test_numeric_criteria_require_finite_numbers(tmp_path, field, value):
    fields = dict(label="Lift", governing="crane_tip_vertical_velocity",
                  caution="0.2", limit="0.4", unit="m/s", poi_offset="[0, 0, 0]")
    fields[field] = value
    body = "criteria:\n  lift:\n" + "".join(f"    {k}: {v}\n" for k, v in fields.items())
    with pytest.raises(ValueError, match=field):
        load_criteria(_write(tmp_path, body))


def test_empty_yaml_refuses_missing_criteria(tmp_path):
    with pytest.raises(ValueError, match="criteria"):
        load_criteria(_write(tmp_path, ""))


@pytest.mark.parametrize("caution, limit", [
    (0.35, 0), (0.35, float("inf")), (float("inf"), float("inf")),
])
def test_direct_thresholds_must_be_finite_and_ordered(caution, limit):
    from dataclasses import replace

    with pytest.raises(ValueError):
        replace(load_criteria()["crane_lift"], caution=caution, limit=limit)
