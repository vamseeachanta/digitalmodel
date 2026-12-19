"""Fail-closed regressions for AQWA findings AQ-10, AQ-12, AQ-13, AQ-14 (issue #4979).

Synthetic inputs only; no AQWA solver is required.
"""

from types import SimpleNamespace

import pandas as pd
import pytest

from digitalmodel.hydrodynamics.aqwa.aqwa_analysis_raos import AqwaRAOs
from digitalmodel.hydrodynamics.aqwa.aqwa_dat_files import AqwaDATFiles
from digitalmodel.hydrodynamics.aqwa.mes_files import MesFiles
from digitalmodel.hydrodynamics.aqwa.viscous_damping_determination import (
    ViscousDampingDetermination,
)


def test_aq10_zero_natural_frequency_is_not_replaced():
    natural = pd.DataFrame(
        {"ROLL(RX)": [0.0, 0.0], "PITCH(RY)": [0.5, 0.5], "HEAVE(Z)": [0.5, 0.5]}
    )
    with pytest.raises(ValueError, match="roll"):
        AqwaRAOs().get_natural_periods(natural)


def test_aq10_peak_frequency_outside_table_is_not_clamped():
    crit = pd.DataFrame(
        {
            "(RAD/S)": [0.3, 0.5, 0.7],
            "ROLL(RX)": [2.0, 5.0, 9.0],
            "PITCH(RY)": [2.0, 5.0, 9.0],
        }
    )
    absd = pd.DataFrame(
        {
            "frequency": [0.3, 0.5, 0.7],
            "RADIATION DAMPING ROLL(X) _ROLL(X)": [1e6, 3e6, 6e6],
            "RADIATION DAMPING PITCH(Y) _PITCH(Y)": [1e6, 3e6, 6e6],
        }
    )
    cfg = {
        "analysis_settings": {
            "damping": {
                "target_damping": {"roll": 10.0, "pitch": 10.0},
                "target_damping_unit": "percent",
                "output": {},
            }
        }
    }
    with pytest.raises(ValueError, match="outside"):
        AqwaRAOs().get_damping_values(
            cfg, crit, absd, {"omega": {"roll": 0.04, "pitch": 0.5}}, "damping"
        )


def test_aq12_deck3_mass_ignores_comments_and_card_ids():
    lines = [
        "      STRC    1",
        " * mass rev 2 total 1.0E7",
        "   1PMAS   98000 1.0E7",
        "   END",
    ]
    assert AqwaDATFiles()._parse_deck3(lines) == pytest.approx(1.0e7, rel=1e-12)


def test_aq12_deck4_inertia_reads_pmas_record_only():
    lines = [
        "          GEOM",
        "     1PMAS     98000 1.0E9 0. 0. 2.0E9 0. 3.0E9",
        " * note 1 2 3 4 5 6",
        " END",
    ]
    inertia = AqwaDATFiles()._parse_deck4(lines)
    assert inertia == {"I44": 1.0e9, "I55": 2.0e9, "I66": 3.0e9}


def test_aq13_mes_unstructured_errors_mark_file(tmp_path):
    (tmp_path / "run1.MES").write_text(
        " **** ERROR **** SOLUTION DIVERGED\n *** FATAL ERROR: matrix singular\n"
    )
    (tmp_path / "run2.mes").write_text(" NORMAL FINISH\n")
    _, errors, status = MesFiles().read_mes_files(str(tmp_path))
    assert status["run1.MES"] == "X"
    assert "run2.mes" in status
    assert sum(sum(c.values()) for msgs in errors.values() for c in msgs.values()) == 2


def test_aq13_mes_missing_directory_raises(tmp_path):
    with pytest.raises(FileNotFoundError):
        MesFiles().read_mes_files(str(tmp_path / "absent"))


@pytest.mark.parametrize(
    "entry",
    [
        {"cd_normal": 1.0, "centroid": (30.0, 0.0, -10.0)},
        {"area": 50.0, "cd_normal": None, "centroid": (30.0, 0.0, -10.0)},
        {"area": 50.0, "cd_normal": 1.0},
    ],
    ids=["area_missing", "cd_missing", "centroid_missing"],
)
def test_aq14_drag_member_missing_property_is_rejected(entry):
    inspection = SimpleNamespace(
        deck_one=SimpleNamespace(cog_coordinates=(0.0, 0.0, -10.0))
    )
    vdd = ViscousDampingDetermination.__new__(ViscousDampingDetermination)
    with pytest.raises(ValueError):
        vdd._build_drag_properties([entry], inspection)
