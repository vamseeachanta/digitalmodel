"""Download units in the upheaval route and tension units in the lateral route (#5181)."""

from pathlib import Path

import pandas as pd
import pytest
import yaml

from digitalmodel.engine import engine
from digitalmodel.subsea.pipeline.lateral_buckling import LateralBuckling
from digitalmodel.subsea.pipeline.upheaval_buckling import UpheavalBuckling

ROOT = Path(__file__).resolve().parents[3]
EXAMPLES = ROOT / "examples" / "workflows"
# 4.4482216152605 N per lbf / 0.0254 m per in.
N_PER_M = 175.126835


def run(tmp_path, name, **changes):
    cfg = yaml.safe_load((EXAMPLES / name / "input.yml").read_text(encoding="utf-8"))
    for key, value in changes.items():
        if value is None:
            cfg["pipeline"].pop(key)
        else:
            cfg["pipeline"][key] = value
    path = tmp_path / "input.yml"
    path.write_text(yaml.safe_dump(cfg), encoding="utf-8")
    return engine(inputfile=str(path))["pipeline"]


@pytest.mark.parametrize(
    "value, unit, check",
    [
        (30.0, "lbf/in", "Pass"),
        (5253.805, "N/m", "Pass"),
        (32.0, "lbf/in", "Fail"),
        (5604.059, "N/m", "Fail"),
    ],
)
def test_one_demand_in_both_units_gives_one_answer(tmp_path, value, unit, check):
    result = run(
        tmp_path, "pipeline-upheaval-buckling", required_download={"value": value, "unit": unit}
    )["upheaval_buckling"]
    # 28.3 lbf/in of cover resistance and 2.9 lbf/in of submerged weight: 31.2137 lbf/in.
    assert result["available_download_N_m"] == pytest.approx(5466.36, abs=0.01)
    in_n_per_m = value * N_PER_M if unit == "lbf/in" else value
    assert result["required_download_N_m"] == pytest.approx(in_n_per_m, rel=1e-6)
    assert result["download_margin_N_m"] == pytest.approx(5466.36 - in_n_per_m, abs=0.02)
    assert result["cover_check"] == check


def test_the_former_key_is_refused_not_reinterpreted():
    # 40 lbf/in failed against 31.2 lbf/in. Read as 40 N/m it would pass against 5,466 N/m.
    with pytest.raises(ValueError, match="compared in lbf/in"):
        UpheavalBuckling().get_required_download({"required_download_N_m": 40.0})


@pytest.mark.parametrize(
    "demand",
    [5000.0, {"value": 5000.0}, {"value": 5000.0, "unit": "kN/m"}, {"unit": "N/m"}],
)
def test_a_demand_needs_a_value_and_a_known_unit(demand):
    with pytest.raises(ValueError, match="required_download"):
        UpheavalBuckling().get_required_download({"required_download": demand})


def test_lateral_route_reads_the_tension_unit(tmp_path):
    def restrained(tension):
        folder = tmp_path / str(len(list(tmp_path.iterdir())))
        folder.mkdir()
        result = run(folder, "pipeline-lateral-buckling", tension=tension)
        return result["lateral_buckling"]["fully_restrained_axial_force"]["L=0"]

    zero = {"start": 0, "end": 0, "lay_tension": 0}
    base = restrained({**zero, "unit": "kip"})  # kips
    assert base == pytest.approx(-253.575)
    assert restrained({**zero, "unit": "kip", "lay_tension": 50}) == pytest.approx(base + 50)
    assert restrained({**zero, "unit": "lbf", "lay_tension": 50_000}) == pytest.approx(base + 50)


def test_lateral_end_tensions_are_converted():
    cfg = {
        "pipeline": {
            "pipe_properties": [{"internal_fluid": {"pressure": 0.0},
                                 "section": {"A": 1.0, "Ai": 1.0}}],
            "system_properties": {"A": 1.0},
            "friction_force": {"axial": 10.0},
            "tension": {"unit": "kip", "start": 3, "end": 2, "lay_tension": 1},
        }
    }
    df = LateralBuckling().get_longitudinal_force_and_stress(
        cfg, pd.DataFrame({"length": [0.0, 100.0]})
    )
    # start - lay = 2,000 lbf at the hot end; end - lay = 1,000 lbf at the cold end.
    assert df["longitudinal_force_hot_end"].tolist() == pytest.approx([2000.0, 1000.0])
    assert df["longitudinal_force_cold_end"].tolist() == pytest.approx([0.0, 1000.0])
