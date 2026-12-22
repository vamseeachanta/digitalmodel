"""Check the public API listed in each routed knowledge pack against live code."""

import re
from pathlib import Path

import pytest
import yaml

from scripts.docs.check_agent_pack_functions import check_pack

ROOT = Path(__file__).resolve().parents[2]
PACKAGES = (
    "subsea/trees",
    "subsea/connectors",
    "subsea/rov",
    "tug",
    "passing_ship_forces",
    "vessel_seakeeping",
    "seismic",
    "seismic/readers",
    "seismic/response_spectrum",
    "uncertainty",
    "residual",
)


@pytest.fixture(scope="module")
def routes():
    registry = ROOT / "docs/registry/module-routing.yaml"
    return {
        row["module"]: row for row in yaml.safe_load(registry.read_text(encoding="utf-8"))["modules"]
    }


@pytest.mark.parametrize("package", PACKAGES)
def test_registered_functions_and_sections(routes, package):
    domain, _, leaf = package.partition("/")
    route = routes[domain]["submodules"][leaf or domain]
    assert route["agent_pack"] == f"src/digitalmodel/{package}/docs/agent-pack.md"
    pack = ROOT / route["agent_pack"]
    assert re.findall(r"^## (\d+)\.", pack.read_text(encoding="utf-8"), re.M) == [
        str(i) for i in range(1, 11)
    ]
    assert check_pack(pack, ROOT) == []


def test_passage_scaling(tmp_path):
    """Synthetic SI case from section 4. Wang's common factor is density times speed squared."""
    from digitalmodel.passing_ship_forces import router

    def passage(speed, **geometry):
        vessel = {"length": 100, "midship_area": 80, **geometry}
        settings = {
            "moored_vessel": vessel,
            "passing_vessel": vessel,
            "water_density": 1025,
            "passing_velocity": speed,
            "separation_distance": 40,
            "stagger": {"values": [0]},
            "output_dir": str(tmp_path / f"{speed}-{len(geometry)}"),
        }
        return router({"passing_ship_forces": settings})["passing_ship_forces"]

    slow = passage(2, beam=12)
    fast = passage(4, beam=12)
    assert slow["hull_overlap_check"] == "clear"
    assert slow["peak_sway_force"] > 0
    assert fast["peak_sway_force"] == pytest.approx(4 * slow["peak_sway_force"])
    assert passage(2)["hull_overlap_check"] == "not_evaluated"


def test_uncertainty_percentiles():
    """Section 4 uses linear interpolation at fractional indices 0.2, 1 and 1.8."""
    import pandas as pd

    from digitalmodel.uncertainty import percentile_summary, run_matrix, spearman_ranks

    samples = pd.DataFrame({"x": [0, 5, 10]})
    runs = run_matrix(lambda row: {"y": 2 * row["x"]}, samples)
    assert percentile_summary(runs, "y") == pytest.approx({"p10": 2, "p50": 10, "p90": 18})
    assert spearman_ranks(runs, ["x"], "y").iloc[0]["coefficient"] == pytest.approx(1)
