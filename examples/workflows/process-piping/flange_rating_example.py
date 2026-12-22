"""ASME B16.5 rating check from a user-supplied table (issue #3844).

Input: flange_rating_group_1_1_test_values.yaml. Test values typed from
memory, not a licensed table; confirm against the cited edition. Replace
it with a table typed from the edition in use before any design decision.
"""

from dataclasses import asdict
from pathlib import Path
import json

from digitalmodel.process_piping.flange_rating import (
    load_rating_table,
    select_class,
    shell_test_pressure,
)

TABLE = Path(__file__).with_name("flange_rating_group_1_1_test_values.yaml")


def run_example() -> dict:
    """500 psig at 250 F: lowest passing class and its shell test pressure."""
    table = load_rating_table(TABLE)
    selection = select_class(table, design_pressure_psig=500, design_temperature_f=250)
    shell = shell_test_pressure(table, selection.lowest_passing_class)
    return {
        "input_status": "test values typed from memory, not a licensed table",
        "selection": asdict(selection),
        "shell_test": asdict(shell),
    }


if __name__ == "__main__":
    print(json.dumps(run_example(), indent=2, default=str))
