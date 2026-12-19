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


def test_aq12_deck4_reads_pmas_written_with_negative_products():
    # Codex review of #5002: get_dc_04_body writes .3e values in 10-character
    # fields; a negative product of inertia fills its field, so it touches
    # the previous coefficient. The parser must read the card it writes.
    cfg = {}
    dc_cfg = {
        "data": {
            "element_type": "PMAS",
            "raw": [{
                "structure": 1, "node": 98000,
                "Ixx": 1.0e9, "Ixy": -1.0e8, "Ixz": -1.0e8,
                "Iyy": 2.0e9, "Iyz": -5.0e7, "Izz": 3.0e9,
            }],
        }
    }
    card = AqwaDATFiles().get_dc_04_body(cfg, dc_cfg)[1]
    assert "1.000e+09-1.000e+08-1.000e+08" in card
    inertia = AqwaDATFiles()._parse_deck4(["          GEOM", card, " END"])
    assert inertia == {"I44": 1.0e9, "I55": 2.0e9, "I66": 3.0e9}


@pytest.mark.parametrize(
    "coefficients",
    [
        "1.000e+09",
        "1.000e+09-1.000e+08-2.000e+08",
        "1.0E9 0. 0. 2.0E9 0.",
        " 1.000e+09-1.000e+08-2.000e+08 2.000e+09-3.000e+08 3.000e+09 1.0",
        " 1.000e+09-1.000e+08      oops 2.000e+09-3.000e+08 3.000e+09",
    ],
)
def test_aq12_deck4_incomplete_or_malformed_card_is_rejected(coefficients):
    """One number must never be split into several to make up six values."""
    card = "     1PMAS     98000 " + coefficients.lstrip()
    with pytest.raises(ValueError, match="Malformed deck 4 PMAS"):
        AqwaDATFiles()._parse_deck4([card])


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
