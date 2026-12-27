"""ROM 3.1-99 5.4.4 bollard pull from brake power, K_PF by propeller system (#7718).

Assumed source: Puertos del Estado, ROM 3.1-99 (Spanish edition, free PDF from
puertos.es, sha256 77a5d964...8d88), 5.4.4, p. 159: T_PF = K_PF W_R / 1000,
T_PF in t, W_R brake power in CV. The formula, K_PF rows and bands are assumed.
1 CV = 75 kgf m/s = 735.49875 W. The comparators are written out here and do
not import the code under test.
"""

import math
from pathlib import Path

import pytest

from digitalmodel.tug.rom31_bollard_pull import (
    KPF_TABLE,
    W_PER_CV,
    bollard_pull_from_brake_power,
)

CV = 0.73549875  # kW per CV


def test_assumed_kpf_rows():
    assert W_PER_CV == pytest.approx(735.49875, abs=1e-9)
    assert KPF_TABLE["fixed_pitch"] == {"500-2000": (10.0, 11.0), "2000-4000": (9.0, 10.0)}
    assert KPF_TABLE["fixed_pitch_nozzle"] == {"500-2000": (11.5, 13.0), "2000-4000": (10.5, 12.0)}
    assert KPF_TABLE["controllable_pitch"] == {"500-2000": (10.5, 11.5), "2000-4000": (9.5, 10.5)}
    assert KPF_TABLE["controllable_pitch_nozzle"] == {"500-2000": (12.5, 13.5), "2000-4000": (11.5, 12.5)}
    assert KPF_TABLE["schottel"] == {"500-2000": (9.0, 10.0), "2000-4000": (8.0, 9.0)}
    assert KPF_TABLE["voith_schneider"] == {"500-2000": (9.0, 9.5), "2000-4000": (8.5, 9.0)}


def test_fixed_pitch_1500_cv():
    r = bollard_pull_from_brake_power(brake_power_kw=1500 * CV, propeller="fixed_pitch")
    assert r["status"] == "assumed"
    assert "assumed" in r["references"][0]
    assert r["brake_power_cv"] == pytest.approx(1500.0, rel=1e-12)
    assert r["band_cv"] == "500-2000"
    assert r["bollard_pull_t"]["min"] == pytest.approx(15.0, rel=1e-12)
    assert r["bollard_pull_t"]["max"] == pytest.approx(16.5, rel=1e-12)
    # toolkit conventional factor 0.011 t/kW: 0.011 * 1103.248 kW = 12.136 t,
    # below the ROM row (15.0 to 16.5 t)
    tk = r["toolkit"]
    assert tk["propulsion"] == "conventional"
    assert tk["bollard_pull_t"] == pytest.approx(0.011 * 1500 * CV, rel=1e-12)
    assert tk["within_rom_range"] is False
    assert tk["ratio_to_rom_mid"] == pytest.approx(0.011 * 1500 * CV / 15.75, rel=1e-12)


def test_schottel_3000_cv_against_toolkit_asd():
    r = bollard_pull_from_brake_power(brake_power_kw=3000 * CV, propeller="schottel")
    assert r["band_cv"] == "2000-4000"
    assert r["bollard_pull_t"]["min"] == pytest.approx(24.0, rel=1e-12)
    assert r["bollard_pull_t"]["max"] == pytest.approx(27.0, rel=1e-12)
    assert r["k_pf_t_per_kw"]["min"] == pytest.approx(8.0 / (1000 * CV), rel=1e-12)
    tk = r["toolkit"]
    assert tk["propulsion"] == "asd"
    assert tk["bollard_pull_t"] == pytest.approx(31.994, abs=1e-3)
    assert tk["ratio_to_rom_mid"] == pytest.approx(31.994195625 / 25.5)
    assert tk["within_rom_range"] is False


def test_rows_without_toolkit_match_have_no_comparison():
    r = bollard_pull_from_brake_power(brake_power_kw=1000 * CV, propeller="controllable_pitch")
    assert r["bollard_pull_t"]["min"] == pytest.approx(10.5, rel=1e-12)
    assert r["toolkit"] is None
    assert any("controllable" in g for g in r["gaps"])


def test_band_edge_2000_cv_uses_lower_band_and_reports_the_other():
    r = bollard_pull_from_brake_power(brake_power_kw=2000 * CV, propeller="voith_schneider")
    assert r["band_cv"] == "500-2000"
    assert r["bollard_pull_t"]["min"] == pytest.approx(18.0, rel=1e-12)
    assert r["bollard_pull_t"]["max"] == pytest.approx(19.0, rel=1e-12)
    assert any("2000-4000" in g for g in r["gaps"])


@pytest.mark.parametrize("cv", [499.0, 4001.0])
def test_outside_table_range_is_not_established(cv):
    r = bollard_pull_from_brake_power(brake_power_kw=cv * CV, propeller="schottel")
    assert r["status"] == "not established"
    assert r["bollard_pull_t"] is None
    assert r["band_cv"] is None


@pytest.mark.parametrize("bad", [0.0, -1.0, math.inf, math.nan, True, "1000"])
def test_bad_power_rejected(bad):
    with pytest.raises(ValueError):
        bollard_pull_from_brake_power(brake_power_kw=bad, propeller="schottel")


def test_unknown_propeller_rejected():
    with pytest.raises(ValueError, match="propeller"):
        bollard_pull_from_brake_power(brake_power_kw=1000.0, propeller="rotor")


def test_voith_schneider_3000_cv_toolkit_factor_inside_rom_row():
    # 0.012 t/kW * 2206.496 kW = 26.478 t, inside 25.5 to 27.0 t (K_PF 8.5 to 9.0)
    r = bollard_pull_from_brake_power(brake_power_kw=3000 * CV, propeller="voith_schneider")
    assert r["bollard_pull_t"]["min"] == pytest.approx(25.5, rel=1e-12)
    assert r["toolkit"]["bollard_pull_t"] == pytest.approx(26.478, abs=1e-3)
    assert r["toolkit"]["within_rom_range"] is True


@pytest.mark.parametrize("kw", [367.5, 2942])
def test_outside_power_message_preserves_cv(kw):
    r = bollard_pull_from_brake_power(brake_power_kw=kw, propeller="schottel")
    assert r["status"] == "not established"
    assert f'{r["brake_power_cv"]} CV' in r["gaps"][0]


def test_schottel_shared_edge_discloses_assumed_choice():
    r = bollard_pull_from_brake_power(brake_power_kw=2000 * CV, propeller="schottel")
    assert r["bollard_pull_t"] == pytest.approx({"min": 18, "mid": 19, "max": 20})
    assert any("assumed" in gap and "500-2000" in gap and "2000-4000" in gap
               for gap in r["gaps"])


def test_published_toolkit_ratio_range():
    # The release script folds the fragment into CHANGELOG.md.
    root = Path(__file__).resolve().parents[2]
    fragment = root / "changelog.d/7718-rom31-bollard-pull.md"
    record = fragment if fragment.exists() else root / "CHANGELOG.md"
    low = 0.011 * 1500 * CV / 15.75
    high = 0.0145 * 3000 * CV / 25.5
    assert f"{low:.2f} to {high:.2f} of the ROM mid" in record.read_text(encoding="utf-8")
