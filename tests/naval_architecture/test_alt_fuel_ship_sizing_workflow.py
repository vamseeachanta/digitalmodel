# ABOUTME: Workflow (router) tests for the alt_fuel_ship_sizing basename,
# ABOUTME: including the synthetic 40k-DWT-bulker YAML fixture end to end.
"""Router tests for basename ``alt_fuel_ship_sizing``.

The synthetic fixture is the hand-verified ~40k DWT bulker-like concept from
``test_alt_fuel_ship_sizing.py``: 4000 nm at 12 kn, 4750 kW shaft + 500 kW
hotel, 50 % fuel cell x 95 % drivetrain, LHV 120 MJ/kg (round-number
override) -> 330 kg/h, 121000 kg voyage fuel, 1856.34 m3 gross tank.
"""

import csv
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.alt_fuel_ship_sizing.workflow import router

FIXTURE = Path(__file__).parent / "fixtures" / "alt_fuel_ship_sizing_bulker40k.yml"


def _fixture_cfg(tmp_path):
    cfg = yaml.safe_load(FIXTURE.read_text())
    cfg["_config_dir_path"] = str(tmp_path)
    cfg["_config_file_path"] = str(tmp_path / FIXTURE.name)
    return cfg


def _no_wind_cfg(tmp_path):
    cfg = _fixture_cfg(tmp_path)
    del cfg["alt_fuel_ship_sizing"]["wind_assist"]
    cfg["alt_fuel_ship_sizing"]["trade_study"]["wind_assist"] = [False]
    return cfg


def test_fixture_fuel_chain_hand_verified(tmp_path):
    """No-wind design point reproduces the hand arithmetic:
    5500 kW electrical, 11000 kW LHV, 330 kg/h, 121000 kg, 1856.34 m3."""
    cfg = router(_no_wind_cfg(tmp_path))
    summary = cfg["alt_fuel_ship_sizing"]["summary"]
    assert summary["electrical_power_kw"] == pytest.approx(5500.0, rel=1e-12)
    assert summary["fuel_lhv_power_kw"] == pytest.approx(11000.0, rel=1e-12)
    assert summary["fuel_mass_flow_kg_per_h"] == pytest.approx(330.0, rel=1e-12)
    assert summary["required_fuel_mass_kg"] == pytest.approx(121000.0, rel=1e-9)
    assert summary["gross_tank_volume_m3"] == pytest.approx(1856.341, rel=1e-6)
    assert summary["bog_rate_percent_per_day"] == pytest.approx(0.251804, rel=1e-5)
    assert summary["fuel_cost"] == pytest.approx(726000.0, rel=1e-9)
    assert cfg["alt_fuel_ship_sizing"]["warnings"] == []


def test_fixture_wind_assist_design_point(tmp_path):
    """With the fixture rose the expected saving is 485.05 kW (hand-verified
    in the library tests); the design-point fuel drops accordingly."""
    cfg = router(_fixture_cfg(tmp_path))
    result = cfg["alt_fuel_ship_sizing"]
    assert result["summary"]["wind_assist_enabled"] is True
    assert result["summary"]["wind_power_saving_kw"] == pytest.approx(
        485.0476, rel=1e-6
    )
    assert result["summary"]["required_fuel_mass_kg"] < 121000.0
    assert result["wind_assist"]["saving_fraction"] == pytest.approx(
        0.1021153, rel=1e-5
    )
    assert len(result["wind_assist"]["bins"]) == 2


def test_routed_sail_matrix_requires_its_original_speed(tmp_path):
    cfg = _fixture_cfg(tmp_path)
    case = cfg["alt_fuel_ship_sizing"]
    case["route"].update(service_speed_kn=15, distance_nm=1500)
    case["powering"].update(shaft_power_kw=500, hotel_load_kw=50)
    case["efficiency"]["electric_drivetrain"] = 1
    del case["fuel"]["lhv_mj_per_kg"]  # Use the hydrogen default, 119.96 MJ/kg.
    del case["trade_study"]
    # Synthetic following wind, 1000 m² sail, Cd = 1 and air density 1.2 kg/m³.
    # Drag in kN = 0.6 (wind speed - ship speed)².
    for speed in (10, 15):
        v = speed * 1852 / 3600
        matrix = dict(ship_speed_mps=v, tws_mps=[10, 12], twa_deg=[90, 180],
                      thrust_kn=[[0, 0.6 * (wind - v)**2] for wind in (10, 12)])
        case["wind_assist"].update(
            thrust_matrix=matrix, propulsive_efficiency=0.65,
            wind_rose=[dict(tws_mps=12, twa_deg=180, probability=1)],
        )
        routed = yaml.safe_load(yaml.safe_dump(cfg))
        if speed == 10:
            with pytest.raises(ValueError, match="ship speed"):
                router(routed)
        else:
            result = router(routed)["alt_fuel_ship_sizing"]
            # 100 h at 369.313303 kW shaft + 50 kW hotel, 50% efficiency and 10% margin.
            assert result["summary"]["effective_shaft_power_kw"] == pytest.approx(369.313303)
            assert result["summary"]["required_fuel_mass_kg"] == pytest.approx(2768.390599)


@pytest.mark.parametrize(("path", "value"), [
    (("route", "service_speed_kn"), True),
    (("powering", "shaft_power_kw"), "4750"),
    (("powering", "shaft_power_kw"), "4.75e3 kW"),
    (("powering", "shaft_power_kw"), "1e999"),
    (("powering", "hotel_load_kw"), "-5e2"),
    (("wind_assist",), False),
    (("wind_assist",), []),
    (("wind_assist", "enabled"), "false"),
    (("wind_assist", "propulsive_efficiency"), True),
    (("wind_assist", "thrust_matrix", "tws_mps", 0), "5"),
    (("wind_assist", "thrust_matrix", "thrust_kn", 0, 0), False),
    (("wind_assist", "thrust_matrix", "thrust_kn", 0), "123"),
    (("wind_assist", "wind_rose", 0), None),
    (("wind_assist", "wind_rose", 0, "twa_deg"), "90"),
    (("wind_assist", "wind_rose", 0, "probability"), False),
    (("trade_study", "wind_assist", 0), "false"),
])
def test_router_refuses_invalid_wind_inputs(tmp_path, path, value):
    cfg = _fixture_cfg(tmp_path)
    target = cfg["alt_fuel_ship_sizing"]
    for key in path[:-1]:
        target = target[key]
    target[path[-1]] = value
    # Booleans raise TypeError (main, #8759); other bad values raise ValueError.
    with pytest.raises((TypeError, ValueError)):
        router(cfg)


def test_fixture_trade_study_and_tonnage(tmp_path):
    cfg = router(_fixture_cfg(tmp_path))
    result = cfg["alt_fuel_ship_sizing"]

    rows = result["trade_study"]
    assert len(rows) == 6  # 3 speeds x (wind off, wind on)
    by_id = {row["case_id"]: row for row in rows}
    assert by_id["v12kn_nowind"]["required_fuel_mass_kg"] == pytest.approx(
        121000.0, rel=1e-9
    )
    # cube law: P(14) = 4750 * (14/12)^3 = 7542.8 kW
    assert by_id["v14kn_nowind"]["shaft_power_kw"] == pytest.approx(
        4750.0 * (14.0 / 12.0) ** 3, rel=1e-12
    )
    assert all(
        by_id[f"v{s:g}kn_wind"]["required_fuel_mass_kg"]
        < by_id[f"v{s:g}kn_nowind"]["required_fuel_mass_kg"]
        for s in (10, 12, 14)
    )

    # ITC 69: V=60000 -> K1 = 0.2 + 0.02*log10(60000) = 0.2955630,
    # GT = 17733.78; Vc=47000, d=10, D=15 -> factor (40/45)^2, no floors.
    ton = result["tonnage"]
    assert ton["gross_tonnage"] == pytest.approx(17733.7815, rel=1e-8)
    assert ton["draught_depth_factor"] == pytest.approx((40.0 / 45.0) ** 2)
    assert not ton["nt_floor_applied"]
    assert ton["net_tonnage"] == pytest.approx(ton["cargo_term"], rel=1e-12)


def test_router_writes_csv_outputs(tmp_path):
    cfg = router(_fixture_cfg(tmp_path))
    result = cfg["alt_fuel_ship_sizing"]
    stem = FIXTURE.stem
    for suffix, key in (
        ("fuel_chain_summary", "fuel_chain_summary_csv"),
        ("wind_assist_bins", "wind_assist_bins_csv"),
        ("trade_study", "trade_study_csv"),
        ("tonnage", "tonnage_csv"),
    ):
        path = tmp_path / "results" / f"{stem}_{suffix}.csv"
        assert path.exists(), suffix
        assert key in result
    with (tmp_path / "results" / f"{stem}_trade_study.csv").open() as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == 6
    assert float(rows[0]["required_fuel_mass_kg"]) > 0.0


def test_router_optional_blocks_omitted(tmp_path):
    cfg = _no_wind_cfg(tmp_path)
    del cfg["alt_fuel_ship_sizing"]["trade_study"]
    del cfg["alt_fuel_ship_sizing"]["tonnage"]
    result = router(cfg)["alt_fuel_ship_sizing"]
    assert "trade_study" not in result
    assert "tonnage" not in result
    assert "wind_assist" not in result
    assert result["summary"]["wind_assist_enabled"] is False


def test_router_rejects_bad_inputs(tmp_path):
    cfg = _fixture_cfg(tmp_path)
    del cfg["alt_fuel_ship_sizing"]["route"]
    with pytest.raises(ValueError):
        router(cfg)

    cfg = _fixture_cfg(tmp_path)
    cfg["alt_fuel_ship_sizing"]["efficiency"]["fuel_cell_lhv"] = -0.5
    with pytest.raises(ValueError):
        router(cfg)

    cfg = _fixture_cfg(tmp_path)
    cfg["alt_fuel_ship_sizing"]["tank"]["bog_handling"] = "flare"
    with pytest.raises(ValueError):
        router(cfg)

    cfg = _fixture_cfg(tmp_path)
    cfg["alt_fuel_ship_sizing"]["wind_assist"]["wind_rose"] = [
        {"tws_mps": 10.0, "twa_deg": 90.0, "probability": 0.9},
        {"tws_mps": 5.0, "twa_deg": 90.0, "probability": 0.9},
    ]
    with pytest.raises(ValueError):
        router(cfg)


def _legs_cfg(tmp_path, dwell_h=720.0):
    """No-wind fixture with the route split into a voyage profile:
    2000 nm at 12 kn -> port dwell -> 2000 nm at 12 kn."""
    cfg = _no_wind_cfg(tmp_path)
    cfg["alt_fuel_ship_sizing"]["route"] = {
        "service_speed_kn": 12.0,
        "legs": [
            {"type": "sea", "distance_nm": 2000.0, "speed_kn": 12.0},
            {"type": "port", "dwell_h": dwell_h},
            {"type": "sea", "distance_nm": 2000.0, "speed_kn": 12.0},
        ],
    }
    return cfg


def test_voyage_profile_port_dwell_drives_tank_size(tmp_path):
    """The legs route (30-day dwell) needs more fuel and tank than the
    single-passage fixture (121000 kg / 1856.34 m3): hand-verified in the
    library tests as 130618.7 kg / 2003.91 m3 (port BOG accrues with zero
    burn). distance_nm is derived from the sea legs."""
    result = router(_legs_cfg(tmp_path))["alt_fuel_ship_sizing"]
    summary = result["summary"]
    assert summary["voyage_profile"] is True
    assert summary["distance_nm"] == pytest.approx(4000.0)
    assert summary["endurance_hours"] == pytest.approx(4000.0 / 12.0, rel=1e-12)
    assert summary["total_voyage_hours"] == pytest.approx(
        4000.0 / 12.0 + 720.0, rel=1e-12
    )
    assert summary["port_dwell_h"] == pytest.approx(720.0)
    assert summary["required_fuel_mass_kg"] == pytest.approx(130618.687, rel=1e-6)
    assert summary["gross_tank_volume_m3"] == pytest.approx(2003.907, rel=1e-6)
    assert summary["bog_lost_kg"] > 0.0

    legs = result["voyage_legs"]
    assert [leg["leg_type"] for leg in legs] == ["sea", "port", "sea"]
    assert legs[1]["fuel_burned_kg"] == 0.0
    assert legs[1]["bog_lost_kg"] == pytest.approx(summary["bog_lost_kg"], rel=1e-12)


def test_voyage_profile_writes_legs_csv(tmp_path):
    result = router(_legs_cfg(tmp_path))["alt_fuel_ship_sizing"]
    assert "voyage_legs_csv" in result
    path = tmp_path / "results" / f"{FIXTURE.stem}_voyage_legs.csv"
    assert path.exists()
    with path.open() as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == 3
    assert rows[1]["leg_type"] == "port"
    assert float(rows[1]["bog_lost_kg"]) > 0.0


def test_single_passage_route_unchanged_without_legs(tmp_path):
    """Backward compatibility: no ``route.legs`` -> no voyage columns, no
    legs CSV, and the original hand-verified numbers."""
    result = router(_no_wind_cfg(tmp_path))["alt_fuel_ship_sizing"]
    assert "voyage_legs" not in result
    assert "voyage_profile" not in result["summary"]
    assert not (tmp_path / "results" / f"{FIXTURE.stem}_voyage_legs.csv").exists()
    assert result["summary"]["required_fuel_mass_kg"] == pytest.approx(
        121000.0, rel=1e-9
    )


def test_voyage_profile_rejects_bad_legs(tmp_path):
    cfg = _legs_cfg(tmp_path)
    cfg["alt_fuel_ship_sizing"]["route"]["legs"][1] = {"type": "anchorage"}
    with pytest.raises(ValueError, match="sea.*port|port.*sea"):
        router(cfg)

    cfg = _legs_cfg(tmp_path)
    cfg["alt_fuel_ship_sizing"]["route"]["legs"] = [
        {"type": "port", "dwell_h": 24.0}
    ]
    with pytest.raises(ValueError, match="sea leg"):
        router(cfg)

    cfg = _legs_cfg(tmp_path)
    del cfg["alt_fuel_ship_sizing"]["route"]["legs"]
    with pytest.raises(ValueError, match="distance_nm"):
        router(cfg)  # no legs and no distance_nm


def test_fuel_preset_nh3(tmp_path):
    """fuel.preset nh3_refrigerated: 11000 kW LHV x 3.6 / 18.6 MJ/kg =
    2129.03 kg/h; net volume uses the 682 kg/m3 refrigerated density."""
    cfg = _no_wind_cfg(tmp_path)
    cfg["alt_fuel_ship_sizing"]["fuel"] = {
        "preset": "nh3_refrigerated",
        "margin_fraction": 0.10,
    }
    summary = router(cfg)["alt_fuel_ship_sizing"]["summary"]
    assert summary["fuel_mass_flow_kg_per_h"] == pytest.approx(
        2129.0323, rel=1e-7
    )
    assert summary["net_tank_volume_m3"] == pytest.approx(
        summary["required_fuel_mass_kg"] / 682.0, rel=1e-12
    )


def test_fuel_preset_with_explicit_override(tmp_path):
    """Explicit values override the preset: methanol density kept, LHV
    overridden to a round 20.0 MJ/kg."""
    cfg = _no_wind_cfg(tmp_path)
    cfg["alt_fuel_ship_sizing"]["fuel"] = {
        "preset": "methanol",
        "lhv_mj_per_kg": 20.0,
        "margin_fraction": 0.10,
    }
    summary = router(cfg)["alt_fuel_ship_sizing"]["summary"]
    assert summary["fuel_mass_flow_kg_per_h"] == pytest.approx(
        11000.0 * 3.6 / 20.0, rel=1e-12
    )
    assert summary["net_tank_volume_m3"] == pytest.approx(
        summary["required_fuel_mass_kg"] / 791.4, rel=1e-12
    )


def test_unknown_fuel_preset_rejected(tmp_path):
    cfg = _no_wind_cfg(tmp_path)
    cfg["alt_fuel_ship_sizing"]["fuel"] = {"preset": "lng"}
    with pytest.raises(ValueError, match="unknown fuel preset"):
        router(cfg)


def test_engine_registers_basename():
    """The engine dispatch table includes basename alt_fuel_ship_sizing."""
    import importlib.util

    spec = importlib.util.find_spec("digitalmodel.engine")
    source = Path(spec.origin).read_text(encoding="utf-8", errors="ignore")
    assert 'basename == "alt_fuel_ship_sizing"' in source
    assert "from digitalmodel.alt_fuel_ship_sizing.workflow import" in source


def test_engine_scientific_notation(tmp_path):
    from digitalmodel.engine import engine

    case = tmp_path / FIXTURE.name
    text = FIXTURE.read_text().replace("4750.0", "4.75e3").replace("500.0", "5E2")
    text = text.replace("[5.0, 10.0]", "[5e0, 1e1]").replace("100.0", "1e2")
    text = text.replace("twa_deg: 90.0", "twa_deg: 9e1")
    case.write_text(text)
    summary = engine(inputfile=str(case))["alt_fuel_ship_sizing"]["summary"]
    # The fixture displaces 0.5 × 100 + 0.25 × 20 = 55 kN at 12 kn.
    expected = 4750.0 - 55.0 * (12 * 1852 / 3600) / 0.70
    assert summary["effective_shaft_power_kw"] == pytest.approx(expected)
    assert summary["electrical_power_kw"] == pytest.approx(expected / 0.95 + 500)


def test_engine_empty_wind_block_is_off(tmp_path):
    from digitalmodel.engine import engine

    case = tmp_path / FIXTURE.name
    required, _, _ = FIXTURE.read_text().partition("  wind_assist:")
    case.write_text(required + "  wind_assist:\n")
    result = engine(inputfile=str(case))["alt_fuel_ship_sizing"]
    assert result["summary"]["wind_assist_enabled"] is False
    assert result["summary"]["effective_shaft_power_kw"] == 4750.0
    assert "wind_assist_bins_csv" not in result

def _passage(tmp_path, *, wind=False):
    cfg = _fixture_cfg(tmp_path) if wind else _no_wind_cfg(tmp_path)
    s = cfg["alt_fuel_ship_sizing"]
    s["route"] = {"service_speed_kn": 10, "legs": [
        {"type": "sea", "distance_nm": 1000, "speed_kn": 10},
    ]}
    s["powering"].update(shaft_power_kw=900, hotel_load_kw=100)
    s["efficiency"]["electric_drivetrain"] = 0.9
    s["trade_study"]["speeds_kn"] = [10]
    if wind:
        s["wind_assist"].update(
            propulsive_efficiency=0.8,
            wind_rose=[dict(tws_mps=10, twa_deg=90, probability=1)],
        )
        s["wind_assist"]["thrust_matrix"]["thrust_kn"][1][1] = 36
    return cfg


def test_yaml_scientific_notation_with_port_dwell(tmp_path):
    cfg = _passage(tmp_path)
    s = cfg["alt_fuel_ship_sizing"]
    s["fuel"] = yaml.safe_load("margin_fraction: 1e-1")
    s["tank"] = yaml.safe_load("u_value_w_per_m2_k: 5e-3")
    s["powering"].update(yaml.safe_load("shaft_power_kw: 9e2"))
    s["route"]["legs"][0].update(yaml.safe_load("shaft_power_kw: 9e2"))
    s["route"]["legs"].append(dict(type="port", dwell_h=720))
    summary = router(cfg)["alt_fuel_ship_sizing"]["summary"]
    # LH2 at 119.96 MJ/kg. At the fixed point, burn plus 720 h of U*A*dT
    # losses equals the initial mass (446 kJ/kg heat of vaporization).
    burn = 1100 * 100 * 3.6 / 0.5 / 119.96 * 1.1
    assert summary["voyage_fuel_kg"] == pytest.approx(burn)
    assert summary["required_fuel_mass_kg"] == pytest.approx(8699.98, abs=0.01)


@pytest.mark.parametrize("value", ["oops", "nan", "1e999"])
def test_invalid_numeric_text_names_field(tmp_path, value):
    cfg = _passage(tmp_path)
    cfg["alt_fuel_ship_sizing"]["fuel"]["margin_fraction"] = value
    with pytest.raises(ValueError, match="margin_fraction"):
        router(cfg)


@pytest.mark.parametrize("exponent, power_kw", [(None, 1555.2), ("2e0", 1296.0)])
def test_voyage_and_trade_study_scale_power_without_curve(tmp_path, exponent, power_kw):
    cfg = _passage(tmp_path)
    s = cfg["alt_fuel_ship_sizing"]
    s["route"]["legs"][0]["speed_kn"] = 12
    s["trade_study"]["speeds_kn"] = [12]
    del s["fuel"]["lhv_mj_per_kg"]
    if exponent is not None:
        s["powering"]["power_speed_exponent"] = exponent
    result = router(cfg)["alt_fuel_ship_sizing"]
    # Admiralty scaling: 900 * (12 / 10)**n, then 1000 nm at 12 kn.
    expected = (power_kw / 0.9 + 100) * (1000 / 12) * 3.6 / 0.5 / 119.96 * 1.1
    assert result["summary"]["required_fuel_mass_kg"] == pytest.approx(expected)
    row = result["trade_study"][0]
    assert row["shaft_power_kw"] == pytest.approx(power_kw)
    assert row["required_fuel_mass_kg"] == pytest.approx(expected)


def test_voyage_uses_speed_curve_without_trade_study(tmp_path):
    cfg = _passage(tmp_path)
    s = cfg["alt_fuel_ship_sizing"]
    del s["trade_study"]
    s["route"]["legs"][0].update(distance_nm=1200, speed_kn=12)
    s["powering"]["speed_power_curve"] = [
        dict(speed_kn=10, shaft_power_kw=900), dict(speed_kn=12, shaft_power_kw=1600),
    ]
    summary = router(cfg)["alt_fuel_ship_sizing"]["summary"]
    # 100 h at 12 kn, 3.6 MJ/kWh, 50% fuel cell, 120 MJ/kg, 10% margin.
    assert summary["required_fuel_mass_kg"] == pytest.approx((1600 / 0.9 + 100) * 6.6)


@pytest.mark.parametrize("speed,power", [(10, 900), (12, 1200)])
def test_wind_reduces_explicit_leg_power_at_leg_speed(tmp_path, speed, power):
    cfg = _passage(tmp_path, wind=True)
    s = cfg["alt_fuel_ship_sizing"]
    s["route"]["legs"][0].update(
        distance_nm=100 * speed, speed_kn=speed, shaft_power_kw=power,
    )
    saved = 36 * speed * 1852 / 3600 / 0.8  # thrust x speed / propulsive efficiency
    summary = router(cfg)["alt_fuel_ship_sizing"]["summary"]
    expected = ((power - saved) / 0.9 + 100) * 6.6
    assert summary["required_fuel_mass_kg"] == pytest.approx(expected)


@pytest.mark.parametrize("block,key", [
    ("leg", "shaft_power_kw"), ("fuel", "lhv_mj_per_kg"),
    ("tank", "length_to_diameter"), ("fuel", "margin_fraction"),
    ("powering", "power_speed_exponent"), ("powering", "shaft_power_kw"),
])
def test_physical_overrides_reject_booleans(tmp_path, block, key):
    cfg = _passage(tmp_path)
    s = cfg["alt_fuel_ship_sizing"]
    target = s["route"]["legs"][0] if block == "leg" else s[block]
    target[key] = True
    with pytest.raises((TypeError, ValueError), match=key):
        router(cfg)


@pytest.mark.parametrize("temperature", [337.8, 345])
def test_methanol_preset_requires_liquid_below_normal_boiling_point(tmp_path, temperature):
    cfg = _passage(tmp_path)
    cfg["alt_fuel_ship_sizing"]["fuel"] = {
        "preset": "methanol", "storage_temperature_k": temperature,
    }
    with pytest.raises(ValueError, match="storage_temperature_k"):
        router(cfg)


def test_ambient_methanol_dwell_has_no_boil_off(tmp_path):
    cfg = _passage(tmp_path)
    s = cfg["alt_fuel_ship_sizing"]
    s["fuel"] = {"preset": "methanol"}
    s["tank"]["insulation_heat_flux_w_per_m2"] = 3
    s["route"]["legs"].append(dict(type="port", dwell_h=720))
    result = router(cfg)["alt_fuel_ship_sizing"]
    # Ambient liquid preset, 19.9 MJ/kg, 1100 kW electrical for 100 h.
    expected = 1100 * 3.6 / 0.5 / 19.9 * 100 * 1.1
    assert result["summary"]["required_fuel_mass_kg"] == pytest.approx(expected)
    assert result["summary"]["bog_lost_kg"] == 0
    assert result["trade_study"][0]["bog_rate_percent_per_day"] == 0


@pytest.mark.parametrize("key,count", [
    ("passengers_in_cabins_up_to_8_berths", -0.5), ("passengers_other", 12.9),
])
def test_fractional_passengers_rejected(tmp_path, key, count):
    cfg = _passage(tmp_path)
    cfg["alt_fuel_ship_sizing"]["tonnage"][key] = count
    with pytest.raises(ValueError, match=key):
        router(cfg)


def test_failed_rerun_preserves_csv_set(tmp_path):
    router(_passage(tmp_path))
    files = {p: p.read_bytes() for p in (tmp_path / "results").glob("*.csv")}
    assert len(files) == 4
    cfg = _passage(tmp_path)
    s = cfg["alt_fuel_ship_sizing"]
    s["route"]["legs"][0]["distance_nm"] = 2000
    s["trade_study"]["speeds_kn"] = []
    with pytest.raises(ValueError, match="speeds_kn"):
        router(cfg)
    assert {p: p.read_bytes() for p in files} == files


def test_failed_csv_replacement_rolls_back_earlier_files(tmp_path, monkeypatch):
    router(_passage(tmp_path))
    files = {p: p.read_bytes() for p in (tmp_path / "results").glob("*.csv")}
    replace = Path.replace

    def fail_trade(self, target):
        if self.name.endswith("_trade_study.csv"):
            raise OSError("trade file locked")
        return replace(self, target)

    monkeypatch.setattr(Path, "replace", fail_trade)
    cfg = _passage(tmp_path)
    cfg["alt_fuel_ship_sizing"]["route"]["legs"][0]["distance_nm"] = 2000
    with pytest.raises(OSError, match="trade file locked"):
        router(cfg)
    assert {p: p.read_bytes() for p in files} == files


@pytest.mark.parametrize("flag", ["false", "true", 0, 1, None, np.int32(0)])
@pytest.mark.parametrize("where", ["enabled", "trade_study"])
def test_textual_wind_flags_rejected_before_assistance(tmp_path, flag, where):
    # Main gave 7,260 kg = (900 / 0.9 + 100) x 6.6; "false" read as True gave
    # 5,562.33 kg by applying 231.5 kW of wind saving to the explicit leg.
    cfg = _passage(tmp_path, wind=True)
    s = cfg["alt_fuel_ship_sizing"]
    s["route"]["legs"][0]["shaft_power_kw"] = 900
    if where == "enabled":
        s["wind_assist"]["enabled"] = flag
    else:
        s["trade_study"]["wind_assist"] = [False, flag]
    with pytest.raises(TypeError, match="true or false"):
        router(cfg)


def test_numpy_false_wind_flag_keeps_unassisted_explicit_leg(tmp_path):
    cfg = _passage(tmp_path, wind=True)
    s = cfg["alt_fuel_ship_sizing"]
    s["route"]["legs"][0]["shaft_power_kw"] = 900
    s["wind_assist"]["enabled"] = np.bool_(False)
    s["trade_study"]["wind_assist"] = [np.bool_(False)]
    summary = router(cfg)["alt_fuel_ship_sizing"]["summary"]
    assert summary["required_fuel_mass_kg"] == pytest.approx((900 / 0.9 + 100) * 6.6)


@pytest.mark.parametrize("point", [
    dict(speed_kn=10, shaft_power_kw=True), dict(speed_kn=True, shaft_power_kw=900),
    dict(speed_kn=10, shaft_power_kw=np.bool_(True)),
    dict(speed_kn=10, shaft_power_kw=np.timedelta64(900, "s")),
    dict(speed_kn=10, shaft_power_kw=float("nan")),
    dict(speed_kn=10, shaft_power_kw=None),
])
def test_speed_curve_rejects_non_numeric_points(tmp_path, point):
    # True as 1 kW sized the 10 kn leg at (1 / 0.9 + 100) x 6.6 = 667.33 kg.
    cfg = _passage(tmp_path)
    s = cfg["alt_fuel_ship_sizing"]
    del s["trade_study"]
    s["powering"]["speed_power_curve"] = [point, dict(speed_kn=12, shaft_power_kw=1600)]
    with pytest.raises((TypeError, ValueError), match="speed_power_curve"):
        router(cfg)


@pytest.mark.parametrize("trade", [True, False])
def test_speed_curve_rejects_conflicting_powers_at_one_speed(tmp_path, trade):
    # Sorting put 450 kW first: (450 / 0.9 + 100) x 6.6 = 3,960 kg.
    cfg = _passage(tmp_path)
    s = cfg["alt_fuel_ship_sizing"]
    if not trade:
        del s["trade_study"]
        s["route"]["legs"][0]["shaft_power_kw"] = 900  # curve unused by the leg
    s["powering"]["speed_power_curve"] = [
        dict(speed_kn=10, shaft_power_kw=900), dict(speed_kn=10, shaft_power_kw=450),
        dict(speed_kn=12, shaft_power_kw=1600),
    ]
    with pytest.raises(ValueError, match="900.0 and 450.0 kW at 10.0 kn"):
        router(cfg)


def test_speed_curve_identical_repeat_and_int32_points(tmp_path):
    cfg = _passage(tmp_path)
    s = cfg["alt_fuel_ship_sizing"]
    s["powering"]["speed_power_curve"] = [
        dict(speed_kn=np.int32(10), shaft_power_kw=np.int32(900)),
        dict(speed_kn=10, shaft_power_kw=900.0), dict(speed_kn=12, shaft_power_kw=1600),
    ]
    summary = router(cfg)["alt_fuel_ship_sizing"]["summary"]
    assert summary["required_fuel_mass_kg"] == pytest.approx(7260)


def test_failed_rollback_keeps_recovery_copies(tmp_path, monkeypatch):
    router(_passage(tmp_path))
    old = {p.name: p.read_bytes() for p in (tmp_path / "results").glob("*.csv")}
    replace = Path.replace

    def locked(self, target):
        # Trade-study target locked; voyage-legs target locked after it is replaced.
        if self.name.endswith("_trade_study.csv"):
            raise OSError("trade file locked")
        if self.name.endswith("_voyage_legs.csv.bak"):
            raise OSError("voyage file locked")
        return replace(self, target)

    monkeypatch.setattr(Path, "replace", locked)
    cfg = _passage(tmp_path)
    cfg["alt_fuel_ship_sizing"]["route"]["legs"][0]["distance_nm"] = 2000
    with pytest.raises(OSError, match="rollback incomplete") as err:
        router(cfg)
    results = tmp_path / "results"
    # The summary was restored even though the voyage-legs restoration failed.
    summary = next(n for n in old if n.endswith("_fuel_chain_summary.csv"))
    assert (results / summary).read_bytes() == old[summary]
    voyage = next(n for n in old if n.endswith("_voyage_legs.csv"))
    assert (results / voyage).read_bytes() != old[voyage]
    backups = list(results.glob(".publish-*/*_voyage_legs.csv.bak"))
    assert len(backups) == 1 and backups[0].read_bytes() == old[voyage]
    assert str(backups[0]) in str(err.value)
