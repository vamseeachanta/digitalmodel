"""Row and pressure-branch regressions for the legacy Method 1 check."""

import math

import pytest

from digitalmodel.structural.pipe_capacity.custom.API_STD_2RD.APISTD2RDMethods import (
    APISTD2RDMethod1Utilization,
)


def load_row(tension=0, moment=0, internal=0, external=0):
    return {
        "LoadCategory": "design",
        "Tension": tension,
        "BendingMoment": moment,
        "InternalPressure": internal,
        "ExternalPressure": external,
    }


def evaluate(*rows):
    cfg = {
        "Method1SLS": {"S": 1000, "A": 1, "OD": 5, "t": 1, "Pb": 20, "Pc": 10},
        "designFactors": {
            "internalPressure": {"design": 0.8},
            "externalPressure": {"design": 0.5},
        },
        "LoadingConditionResults": list(rows),
    }
    return APISTD2RDMethod1Utilization(cfg)["LoadingConditionResults"]


@pytest.mark.parametrize("loads", [{"tension": 10}, {"moment": 3}], ids=["tension", "bending"])
def test_each_row_uses_its_own_mechanical_loads(loads):
    (standalone,) = evaluate(load_row(**loads))
    unloaded, loaded = evaluate(load_row(), load_row(**loads))

    assert unloaded["Method1Utilization"] == 0
    assert standalone["Method1Utilization"] > 1
    assert loaded["Method1Utilization"] == pytest.approx(standalone["Method1Utilization"])


@pytest.mark.parametrize(
    "internal, external, condition, factor, resistance",
    [
        (3, 0, "Internal OverPressure", 0.8, 20),
        (0, 3, "External OverPressure", 0.5, 10),
        (3, 3, "Internal OverPressure", 0.8, 20),
    ],
)
def test_report_matches_applied_pressure_branch(internal, external, condition, factor, resistance):
    baseline, result = evaluate(
        load_row(tension=1), load_row(tension=1, internal=internal, external=external)
    )

    # Equal pressure in the baseline gives the uncorrected internal factor.
    normalized_load = baseline["Method1Utilization"] * 0.8
    expected_factor = math.sqrt(factor**2 - ((internal - external) / resistance) ** 2)
    assert result["Method1Utilization"] == pytest.approx(normalized_load / expected_factor)
    assert (result["PressureCondition"], result["DesignFactor"]) == (condition, factor)
