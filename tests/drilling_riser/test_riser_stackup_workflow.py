from pathlib import Path

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.engine import engine


def test_riser_stackup_workflow_writes_profile_next_to_input(tmp_path):
    """The riser_stackup workflow runs through the canonical engine path and
    writes the effective-tension profile beside the input file."""
    cfg = {
        "basename": "riser_stackup",
        "riser_stackup": {
            "submerged_weight_kn": 1000.0,
            "dynamic_factor": 1.3,
            "od_mm": 533.4,
            "design_pressure_mpa": 20.0,
            "smys_mpa": 552.0,
            "barlow_safety_factor": 1.6,
            "buoyancy_uplift_kn": 250.0,
            "internal_area_m2": 0.16,
            "mud_density_kn_m3": 13.0,
            "mud_column_m": 1500.0,
            "seawater_density_kn_m3": 10.05,
            "seawater_column_m": 1500.0,
            "depth_factors": [0.0, 0.5, 1.0],
            "output_dir": "results",
        },
        "default": {"log_level": "INFO", "config": {"overwrite": {"output": True}}},
    }
    input_path = tmp_path / "case.yml"
    input_path.write_text(yaml.safe_dump(cfg, sort_keys=False))

    result = engine(inputfile=str(input_path))

    summary = result["riser_stackup"]
    profile_csv = Path(summary["profile_csv"])
    if not profile_csv.is_absolute():
        profile_csv = Path.cwd() / profile_csv
    profile = pd.read_csv(profile_csv)

    assert profile_csv.resolve() == (
        tmp_path / "results" / "case_riser_stackup.csv"
    ).resolve()
    assert summary["top_tension_required_kn"] == pytest.approx(1.3 * 1458)
    assert summary["wall_thickness_required_mm"] == pytest.approx(
        (20.0 * 533.4 * 1.6) / (2.0 * 552.0)
    )
    assert summary["min_slip_ring_tension_kn"] == pytest.approx(
        1000.0 * 1.05 - 250.0 * 0.96 + 0.16 * (13.0 * 1500.0 - 10.05 * 1500.0)
    )
    assert profile["depth_factor"].tolist() == pytest.approx([0.0, 0.5, 1.0])
    assert profile["effective_tension_kn"].tolist() == pytest.approx(
        [1895.4, 1166.4, 437.4]
    )


def _profile_case(tmp_path, **overrides):
    return dict(riser_stackup=dict(output_dir=tmp_path, depth_factors=[0, 1],
                                   od_mm=500, design_pressure_mpa=20, smys_mpa=400,
                                   submerged_weight_kn=1000, **overrides))


def test_profile_factor(tmp_path):
    from digitalmodel.drilling_riser.workflow import router
    with pytest.raises(ValueError):
        router(_profile_case(tmp_path, barlow_safety_factor=.5))


def test_profile_survives_rejection(tmp_path):
    from digitalmodel.drilling_riser.workflow import router
    path = Path(router(_profile_case(tmp_path))["riser_stackup"]["profile_csv"])
    before = path.read_bytes()
    bad = _profile_case(tmp_path, buoyancy_uplift_kn=250)
    bad["riser_stackup"]["submerged_weight_kn"] = 500
    with pytest.raises(ValueError):
        router(bad)
    assert path.read_bytes() == before


def test_buoyant_string_keeps_signed_load_in_profile(tmp_path):
    from digitalmodel.drilling_riser.workflow import router

    cfg = _profile_case(tmp_path, dynamic_factor=1.3, buoyancy_uplift_kn=np.int32(1050),
                        internal_area_m2=0.16, mud_density_kn_m3=10.05, mud_column_m=1500,
                        seawater_density_kn_m3=10.05, seawater_column_m=1500)
    cfg["riser_stackup"].update(submerged_weight_kn=np.int32(1000), od_mm=533.4,
                                smys_mpa=552, depth_factors=[0, 0.5, 1])
    summary = router(cfg)["riser_stackup"]
    # Equal heads cancel. ABS 2017 Eq. (3.2) gives 1050 - 1008 = 42 kN,
    # above 1.3 times the net -50 kN. T(d) = 42 - (-50)d.
    assert summary["min_slip_ring_tension_kn"] == pytest.approx(42)
    assert summary["top_tension_required_kn"] == pytest.approx(42)
    profile = pd.read_csv(summary["profile_csv"])
    assert profile["effective_tension_kn"].tolist() == pytest.approx([42, 67, 92])


def test_net_buoyant_string_floors_top_tension_at_zero(tmp_path):
    from digitalmodel.drilling_riser.workflow import router

    cfg = _profile_case(tmp_path, dynamic_factor=1.3, buoyancy_uplift_kn=np.int32(1100),
                        internal_area_m2=0.16, mud_density_kn_m3=10.05, mud_column_m=1500,
                        seawater_density_kn_m3=10.05, seawater_column_m=1500)
    cfg["riser_stackup"].update(depth_factors=[0, 0.5, 1])
    summary = router(cfg)["riser_stackup"]
    # Net -100 kN, dynamic -130 kN, minimum 1.05 x 1000 - 0.96 x 1100 = -6 kN.
    # Both negative, so the top tension is 0 and T(d) = 0 - (-100)d.
    assert summary["min_slip_ring_tension_kn"] == pytest.approx(-6)
    assert summary["top_tension_required_kn"] == 0
    profile = pd.read_csv(summary["profile_csv"])
    assert profile["effective_tension_kn"].tolist() == pytest.approx([0, 50, 100])


def test_profile_refuses_invalid_numbers_before_conversion(tmp_path):
    from digitalmodel.drilling_riser.workflow import router

    cfg = _profile_case(tmp_path, dynamic_factor=1, barlow_safety_factor=1, f_wt=1.05, f_bt=0.96,
                        buoyancy_uplift_kn=250, internal_area_m2=0.16, mud_density_kn_m3=10.05,
                        mud_column_m=1500, seawater_density_kn_m3=10.05, seawater_column_m=1500)
    settings = cfg["riser_stackup"]
    for bad in (True, np.bool_(True), None, np.ma.masked, float("nan"), float("inf"),
                np.datetime64("2000-01-01"), np.timedelta64(1, "s"), 1j, "bad", "1"):
        for key in sorted(settings.keys() - {"output_dir", "depth_factors"}):
            with pytest.raises((TypeError, ValueError)):
                router({"riser_stackup": {**settings, key: bad}})
        for grid in ([0, bad], dict(start=bad, stop=1, num=2), dict(start=0, stop=bad, num=2),
                     dict(start=0, stop=1, num=bad)):
            with pytest.raises((TypeError, ValueError)):
                router({"riser_stackup": dict(settings, depth_factors=grid)})
    for invalid in (dict(dynamic_factor=0.8), dict(submerged_weight_kn=-1),
                    dict(depth_factors=dict(start=0, stop=1, num=2.5))):
        with pytest.raises(ValueError):
            router({"riser_stackup": {**settings, **invalid}})
    for partial in (dict(f_wt=None), dict(buoyancy_uplift_kn=None)):
        with pytest.raises(ValueError, match="slip-ring inputs missing"):
            router(_profile_case(tmp_path, **partial))
    assert not list(tmp_path.glob("*.csv"))
