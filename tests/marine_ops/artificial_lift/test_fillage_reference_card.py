"""Pump-fillage rule on the stored downhole cards, isolated from the solver.

Each retained field capture stores the downhole card and the pump fillage
computed by the program that originally analysed the well. Applying
``calculate_pump_fillage`` to that stored card tests only the corner-based
fillage definition. It is cross-program agreement, not a field measurement of
fillage. See src/digitalmodel/marine_ops/artificial_lift/dynacard/evidence.md.
"""

import json
from pathlib import Path

import pytest

from digitalmodel.marine_ops.artificial_lift.dynacard.calculations import (
    calculate_pump_fillage,
)
from digitalmodel.marine_ops.artificial_lift.dynacard.data_loader import (
    get_expected_downhole_card,
    get_expected_results,
)

DATA_DIR = Path(__file__).with_name("test_data")

# Stored program fillage (percent), read from each file's
# downholeCardAnalysis["Pump Fillage"]; capture 001 stores none.
STORED_FILLAGE = {2: 88.37, 3: 97.52, 4: 97.92, 5: 95.40}

# Measured on 19 Dec 2026: 88.54, 98.15, 98.75, 95.40 (maximum 0.83 points).
# Criterion: within 1.0 percentage point of the stored value.
CRITERION_POINTS = 1.0


@pytest.mark.parametrize("number, stored", sorted(STORED_FILLAGE.items()))
def test_fillage_rule_on_stored_downhole_card(number, stored):
    raw = json.loads((DATA_DIR / f"cleansed_well_{number:03d}.json").read_text())
    assert get_expected_results(raw)["pump_fillage"] == stored
    card = get_expected_downhole_card(raw)
    assert card is not None
    fillage = calculate_pump_fillage(card).fillage
    assert abs(fillage - stored) < CRITERION_POINTS


def test_capture_without_stored_fillage_is_not_scored():
    raw = json.loads((DATA_DIR / "cleansed_well_001.json").read_text())
    assert get_expected_results(raw)["pump_fillage"] is None
