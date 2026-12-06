"""May 2021 inventory entries used to select an initial coating factor."""

from pathlib import Path

import pytest

from digitalmodel.cathodic_protection._kernels import current_demand
from digitalmodel.cathodic_protection.b401_tables import PaintCategory
from tests.cathodic_protection.test_b401_tables import table_4


@pytest.mark.parametrize(
    ("selection", "surface", "expected_amps"),
    [
        ("I", "Paint coating", 1.0),
        ("II", "Paint coating", 0.5),
        ("III", "Paint coating", 0.2),
        ("IV", "Paint coating", 0.2),
        ("bare", "Bare steel", 10.0),
    ],
)
def test_inventory_initial_demand(selection, surface, expected_amps):
    root = Path(__file__).resolve().parents[2]
    inventory = root / "docs/domains/cathodic_protection/standards-inventory.md"
    section = inventory.read_text(encoding="utf-8").partition("#### 2021 Edition")[2]
    section = section.partition("\n### ")[0]
    rows = [
        [cell.strip() for cell in line.strip().strip("|").split("|")]
        for line in section.splitlines() if line.lstrip().startswith("|")
    ]
    matches = [row for row in rows if row[0] == selection]
    assert len(matches) == 1, f"Expected one May 2021 inventory entry for {selection!r}"
    _, description, factor = matches[0]
    assert description == surface

    initial_by_paint, _ = table_4("2021")
    expected_factor = 1.0 if selection == "bare" else initial_by_paint[PaintCategory(selection)]
    assert float(factor) == expected_factor
    assert current_demand(100.0, 0.10, float(factor)) == expected_amps
