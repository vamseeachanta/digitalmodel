"""Issue #1885: every label through the field-health round trip, three seeds.

Path under test is the production caller with no doubles:
generated pump card -> forward model up the rod string -> default
everitt_jennings inverse -> classifier -> ``field_health`` status.
Geometry is the field-health example (1.0 in x 5000 ft rods, 1.75 in pump at
5000 ft, 10 SPM). Seeds are test inputs, not engineering constants.

Two contracts are checked separately:

* severity: the reported ``health_status`` equals the status of the supplied
  label. A failure or critical label shall never come back lower.
* label: the reported classification equals the supplied label.

Measured misses on main (19 Dec 2026, stored 19-feature classifier) are strict
xfails: each names the label it comes back as, and the test turns red when a
miss is repaired or a new one appears. A strict xfail records a known defect;
it is not evidence that the defect is repaired. These are synthetic
round-trip results; classifier field accuracy is NOT_EVALUATED.
"""

import pytest

from digitalmodel.marine_ops.artificial_lift import field_health
from digitalmodel.marine_ops.artificial_lift.dynacard.card_generators import (
    ALL_GENERATORS,
    SYNTHETIC_LABEL_EXCLUSIONS,
)

SEEDS = (0, 7, 42)

# (mode, seed) -> label returned through the default round trip.
KNOWN_LABEL_MISSES = {
    ("TUBING_MOVEMENT", 0): "PARAFFIN_RESTRICTION",
    ("TUBING_MOVEMENT", 7): "NORMAL",
    ("TUBING_MOVEMENT", 42): "NORMAL",
    ("PLUNGER_UNDERTRAVEL", 0): "NORMAL",
    ("PLUNGER_UNDERTRAVEL", 7): "NORMAL",
    ("PLUNGER_UNDERTRAVEL", 42): "NORMAL",
    ("VALVE_LEAK_SV", 0): "NORMAL",
    ("DELAYED_TV_CLOSURE", 0): "VALVE_LEAK_TV",
    ("DELAYED_TV_CLOSURE", 7): "VALVE_LEAK_TV",
    ("DELAYED_TV_CLOSURE", 42): "VALVE_LEAK_TV",
    ("SAND_ABRASION", 0): "BENT_BARREL",
    ("SAND_ABRASION", 7): "BENT_BARREL",
    ("SAND_ABRASION", 42): "BENT_BARREL",
    ("EXCESSIVE_VIBRATION", 0): "NORMAL",
    ("EXCESSIVE_VIBRATION", 7): "PARAFFIN_RESTRICTION",
    ("EXCESSIVE_VIBRATION", 42): "NORMAL",
}

PROTECTED_STATUSES = {"failure", "critical"}


def _expected_status(mode):
    return field_health._health_status(mode)


@pytest.fixture(scope="module")
def rows():
    """One field-health run over all 60 synthetic wells."""
    settings = {
        "well_defaults": {
            "rod": {"diameter": 1.0, "length": 5000.0},
            "pump": {"diameter": 1.75, "depth": 5000.0},
            "spm": 10.0,
        },
        "wells": [
            {"api14": f"{mode}|{seed}", "synthetic_card": {"mode": mode, "seed": seed}}
            for mode in ALL_GENERATORS
            for seed in SEEDS
        ],
    }
    result = field_health.run_field_troubleshooter(settings)
    return {row["api14"]: row for row in result}


def _cases(xfail_when):
    for mode in ALL_GENERATORS:
        for seed in SEEDS:
            miss = KNOWN_LABEL_MISSES.get((mode, seed))
            marks = ()
            if miss is not None and xfail_when(mode, miss):
                marks = pytest.mark.xfail(
                    strict=True,
                    reason=f"#1885: {mode} seed {seed} returns as {miss}",
                )
            yield pytest.param(mode, seed, marks=marks, id=f"{mode}-{seed}")


def test_every_generator_label_is_covered():
    assert len(ALL_GENERATORS) == 20
    assert {mode for mode, _ in KNOWN_LABEL_MISSES} <= set(ALL_GENERATORS)
    assert set(SYNTHETIC_LABEL_EXCLUSIONS) <= {mode for mode, _ in KNOWN_LABEL_MISSES}


@pytest.mark.parametrize(
    "mode,seed",
    list(_cases(lambda mode, miss: _expected_status(miss) != _expected_status(mode))),
)
def test_round_trip_keeps_the_severity_of_every_label(rows, mode, seed):
    row = rows[f"{mode}|{seed}"]
    assert row["health_status"] == _expected_status(mode)


@pytest.mark.parametrize("mode,seed", list(_cases(lambda mode, miss: True)))
def test_round_trip_keeps_every_label(rows, mode, seed):
    assert rows[f"{mode}|{seed}"]["diagnostic_classification"] == mode


def test_no_failure_or_critical_label_is_downgraded(rows):
    """The #1885 safety property, unconditionally: no xfail applies here."""
    protected = [m for m in ALL_GENERATORS if _expected_status(m) in PROTECTED_STATUSES]
    assert "ROD_PARTING" in protected
    downgraded = {
        (mode, seed): rows[f"{mode}|{seed}"]["health_status"]
        for mode in protected
        for seed in SEEDS
        if field_health.STATUS_RANK[rows[f"{mode}|{seed}"]["health_status"]]
        < field_health.STATUS_RANK[_expected_status(mode)]
    }
    assert downgraded == {}


def test_known_misses_are_exactly_the_measured_ones(rows):
    """The xfail table matches the run, so a stale entry cannot hide a change."""
    measured = {
        (mode, seed): rows[f"{mode}|{seed}"]["diagnostic_classification"]
        for mode in ALL_GENERATORS
        for seed in SEEDS
        if rows[f"{mode}|{seed}"]["diagnostic_classification"] != mode
    }
    assert measured == KNOWN_LABEL_MISSES
