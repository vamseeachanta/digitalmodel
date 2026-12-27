"""router review for #7860 (report revision K): hand case H10 and findings F8, F9."""

import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.well_access.router import router

EXAMPLE = Path(__file__).resolve().parents[2] / "examples/workflows/well-access"


def _cfg(tmp_path, **well_access):
    cfg = yaml.safe_load((EXAMPLE / "input.yml").read_text(encoding="utf-8"))
    cfg = copy.deepcopy(cfg)
    cfg["_config_dir_path"] = str(EXAMPLE)
    cfg["well_access"]["outputs"] = {"directory": str(tmp_path)}
    for key, value in well_access.items():
        if key in ("facility_availability", "first_production_year"):
            cfg["well_access"]["well_program"][key] = value
        else:
            cfg["well_access"][key] = value
    return cfg


def test_shipped_example_by_hand(tmp_path):
    """H10: 8 wells, 25 years, dry tree (m = 1), the shipped calibration.yml.

    LWI 8 x (3 x 0.12 + 7 x 0.18 + 15 x 0.26) = 44.16; workover 8 x (5 x 0.015 +
    10 x 0.035 + 10 x 0.055) = 7.8; recompletion 8 x (10 x 0.008 + 15 x 0.020) = 3.04.
    Downtime 44.16 x 8 + 7.8 x 45 + 3.04 x 60 = 886.68 days over 8 x 25 x 365 = 73 000
    well-days; U = 0.95 x (1 - 886.68 / 73 000) = 0.938461.
    """
    out = router(_cfg(tmp_path))["well_access"]
    events = {e["intervention_type"]: e for e in out["primary"]["events"]}
    assert events["light_well_intervention"]["realized"] == pytest.approx(44.16, abs=1e-9)
    assert events["workover"]["realized"] == pytest.approx(7.8, abs=1e-9)
    assert events["recompletion"]["realized"] == pytest.approx(3.04, abs=1e-9)
    uptime = out["primary"]["uptime"]
    assert uptime["f_intervention"] == round(886.68 / 73000, 6)
    assert uptime["field_uptime"] == round(0.95 * (1 - 886.68 / 73000), 4)
    # Subsea m = 0.80 / 0.60 / 0.45 defers 8.832 + 3.12 + 1.672 = 13.624 events.
    assert out["comparison"]["deltas"]["deferred_backlog_delta_events"] == pytest.approx(13.624, abs=1e-9)


@pytest.mark.parametrize("value", [True, "90"])
def test_deferred_loss_is_not_coerced(tmp_path, value):
    """F8: float() in the router turned True into 1 day and "90" into 90 days."""
    with pytest.raises((TypeError, ValueError), match="deferred_loss_per_event_days"):
        router(_cfg(tmp_path, deferred_loss_per_event_days=value))


@pytest.mark.parametrize("value", [True, "0.95"])
def test_facility_availability_is_not_coerced(tmp_path, value):
    """F8: float() in the router turned True into A_facility 1.0."""
    with pytest.raises((TypeError, ValueError), match="facility_availability"):
        router(_cfg(tmp_path, facility_availability=value))


@pytest.mark.parametrize("value", [2020.7, True, "2020"])
def test_first_production_year_is_a_whole_year(tmp_path, value):
    """F9: int() in the router truncated 2020.7 to 2020 and turned True into 1."""
    with pytest.raises((TypeError, ValueError), match="first_production_year"):
        router(_cfg(tmp_path, first_production_year=value))


def test_whole_float_year_and_integer_inputs_are_kept(tmp_path):
    out = router(_cfg(tmp_path, first_production_year=2020.0,
                      deferred_loss_per_event_days=90))["well_access"]
    assert out["well_program"]["first_production_year"] == 2020
    assert out["deferred_loss_per_event_days"] == 90.0
