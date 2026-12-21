# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Value-asserting checks for ``hydrodynamics/rao_analysis`` (issue 2672).

The module reads OrcaFlex displacement-RAO tables, selects draughts and
filters sea-state RAO points by a plan-view box. It computes no vessel
response itself, so these checks assert that the numbers it carries are the
numbers it was given, for the draught it was asked for, and that the box
filter keeps exactly the points inside its stated bounds. All inputs are
synthetic; expected values are written out by hand below.
"""

import pytest

from digitalmodel.hydrodynamics.rao_analysis import RAOAnalysis

RAO_COLUMNS = (
    "RAOPeriodOrFrequency, RAOSurgeAmp, RAOSurgePhase, RAOSwayAmp, RAOSwayPhase, "
    "RAOHeaveAmp, RAOHeavePhase, RAORollAmp, RAORollPhase, RAOPitchAmp, "
    "RAOPitchPhase, RAOYawAmp, RAOYawPhase"
)


def _rao_block(heave_amps):
    """Two directions x two periods, OrcaFlex YAML layout.

    Heave amplitude per (direction, period) comes from ``heave_amps``; every
    other column is a distinct marker so a column shift would be detected.
    """
    block = []
    for direction, amps in heave_amps.items():
        rows = []
        for period, heave in amps.items():
            rows.append([period, 0.11, 10, 0.22, 20, heave, 30,
                         0.33, 40, 0.44, 50, 0.55, 60])
        block.append({"RAODirection": direction, RAO_COLUMNS: rows})
    return block


# Distinct heave amplitudes per draught make a wrong-draught lookup visible.
LIGHT = {0: {8.0: 0.25, 12.0: 0.75}, 90: {8.0: 0.5, 12.0: 1.25}}
DEEP = {0: {8.0: 0.125, 12.0: 0.625}, 90: {8.0: 0.375, 12.0: 1.125}}


@pytest.fixture
def vessel_file_data():
    return [{
        "Name": "box_barge",
        "Draughts": [
            {"Name": "light", "DisplacementRAOs": {"RAOs": _rao_block(LIGHT)}},
            {"Name": "deep", "DisplacementRAOs": {"RAOs": _rao_block(DEEP)}},
        ],
    }]


def _heave_table(frame):
    return {
        (row["RAODirection"], row["RAOPeriodOrFrequency"]): row["RAOHeaveAmp"]
        for _, row in frame.iterrows()
    }


def _expected(table):
    return {(d, t): a for d, amps in table.items() for t, a in amps.items()}


def test_rao_table_preserves_every_amplitude_and_phase():
    frame = RAOAnalysis().get_DisplacementRAOs_for_draught(_rao_block(LIGHT))
    assert list(frame.columns) == ["RAODirection"] + [
        c.strip() for c in RAO_COLUMNS.split(",")
    ]
    assert len(frame) == 4
    assert _heave_table(frame) == _expected(LIGHT)
    for column, value in {"RAOSurgeAmp": 0.11, "RAOSwayPhase": 20,
                          "RAOHeavePhase": 30, "RAOYawPhase": 60}.items():
        assert set(frame[column]) == {value}


@pytest.mark.parametrize("requested, expected", [
    (["deep"], {"deep": DEEP}),
    (["deep", "light"], {"deep": DEEP, "light": LIGHT}),
    ([], {"light": LIGHT, "deep": DEEP}),
])
def test_selected_draught_returns_its_own_raos(vessel_file_data, requested, expected):
    """A subset or reordering of draughts must return each draught's RAOs.

    Before issue 2672 a request for ``["deep"]`` returned the ``light``
    table under the ``deep`` label, because the stored index was the
    position in the request list.
    """
    analysis = RAOAnalysis()
    vessel_cfg = {"Name": "synthetic.yml", "vessel_name": "box_barge",
                  "draughts": requested}
    vessel = analysis.get_vessel_data(vessel_file_data, vessel_cfg, ["box_barge"])
    draughts = analysis.get_draught_indices(vessel_cfg, vessel)
    tables = analysis.get_rao_data_for_vessel(vessel, draughts)
    assert list(tables) == list(expected)
    for name, table in expected.items():
        assert _heave_table(tables[name]) == _expected(table)


def test_unknown_draught_is_rejected(vessel_file_data):
    analysis = RAOAnalysis()
    vessel_cfg = {"Name": "synthetic.yml", "vessel_name": "box_barge",
                  "draughts": ["ballast"]}
    vessel = analysis.get_vessel_data(vessel_file_data, vessel_cfg, ["box_barge"])
    with pytest.raises(ValueError, match="ballast"):
        analysis.get_draught_indices(vessel_cfg, vessel)


SEASTATE_KEY = (
    "SeaStateRAODirection, SeaStateRAOPeriodOrFrequency, SeaStateRAOX, "
    "SeaStateRAOY, SeaStateRAOZ, SeaStateRAOPotentialAmp, "
    "SeaStateRAOPotentialPhase, SeaStateRAOGradientXAmp, "
    "SeaStateRAOGradientXPhase, SeaStateRAOGradientYAmp, "
    "SeaStateRAOGradientYPhase, SeaStateRAOGradientZAmp, "
    "SeaStateRAOGradientZPhase"
)


def test_seastate_filter_keeps_points_strictly_inside_the_box():
    """Box: x in (10 - 20/2 - 1, 10 + 20/2 + 1) = (-1, 21),
    y in (0 - 8/2 - 1, 0 + 8/2 + 1) = (-5, 5), both bounds exclusive.
    """
    points = {
        "centre": (10.0, 0.0, True),
        "near_x_low": (-0.99, 4.99, True),
        "near_x_high": (20.99, -4.99, True),
        "on_x_low": (-1.0, 0.0, False),
        "on_y_high": (10.0, 5.0, False),
        "outside": (30.0, 0.0, False),
    }
    rows = [[0, 8.0, x, y, -2.0, 1.5, 0, 0, 0, 0, 0, 0, 0]
            for x, y, _ in points.values()]
    vessel = [{"Draughts": [{"SeaStateRAOs": {SEASTATE_KEY: rows}}]}]
    analysis = RAOAnalysis()
    analysis.cfg = {"rao_plot": {"seastate": {"filter": {
        "cog": {"x": 10.0, "y": 0.0}, "l": 20.0, "w": 8.0,
        "beyond_boundary": 1.0}}}}
    kept, _ = analysis.filter_orcaflex_seastate_raos(vessel)
    expected = [(x, y) for x, y, inside in points.values() if inside]
    assert [(row[2], row[3]) for row in kept] == expected
    assert all(row[5] == 1.5 for row in kept)
