import math
from pathlib import Path

import pandas as pd
import pytest
import yaml

from digitalmodel.engine import engine

BASE_BEAM = (
    Path(__file__).resolve().parents[3]
    / "src/digitalmodel/base_configs/modules/elastic_buckling/elastic_buckling.yml"
)


def test_elastic_buckling_workflow_matches_euler_column(tmp_path):
    length = 3.0
    elements = 8
    youngs_modulus = 2.10e11
    inertia = 8.10e-6
    area = 1.0e-2
    euler_load = math.pi**2 * youngs_modulus * inertia / length**2
    nodes = [
        {"id": index, "x": length * index / elements, "y": 0.0}
        for index in range(elements + 1)
    ]
    beam_elements = [
        {
            "id": index,
            "node1": index,
            "node2": index + 1,
            "E": youngs_modulus,
            "I": inertia,
            "A": area,
        }
        for index in range(elements)
    ]
    cfg = {
        "basename": "elastic_buckling",
        "elastic_buckling": {
            "nodes": nodes,
            "elements": beam_elements,
            "boundary_conditions": {"pinned_nodes": [0, elements]},
            "loads": [{"node": elements, "direction": "x", "magnitude": -1.0}],
            "material": {
                "E": youngs_modulus,
                "nu": 0.3,
                "rho": 7850.0,
                "sigma_y": 4.48e8,
            },
            "axial_force": 1.0,
            "num_modes": 3,
            "reference": {
                "effective_length_factor": 1.0,
                "euler_tolerance": 0.05,
            },
            "output_dir": "results",
        },
        "default": {"log_level": "INFO", "config": {"overwrite": {"output": True}}},
    }
    input_path = tmp_path / "case.yml"
    input_path.write_text(yaml.safe_dump(cfg, sort_keys=False))

    result = engine(inputfile=str(input_path))

    summary = result["elastic_buckling"]
    csv_path = Path(summary["results_csv"])
    if not csv_path.is_absolute():
        csv_path = Path.cwd() / csv_path
    mode_results = pd.read_csv(csv_path)

    assert csv_path.resolve() == (
        tmp_path / "results" / "case_elastic_buckling.csv"
    ).resolve()
    assert summary["status"] == "completed"
    assert summary["num_modes"] == 3
    assert summary["first_critical_load"] > 0.0
    assert summary["euler_reference_load"] == pytest.approx(euler_load)
    assert summary["first_critical_load"] == pytest.approx(euler_load, rel=0.05)

    assert len(mode_results) == 3
    assert mode_results["critical_load"].iloc[0] == pytest.approx(
        summary["first_critical_load"]
    )
    assert mode_results["critical_load"].iloc[1] > mode_results["critical_load"].iloc[0]
    assert mode_results["critical_load"].iloc[1] == pytest.approx(
        4.0 * euler_load,
        rel=0.05,
    )
    assert not math.isclose(
        mode_results["critical_load"].iloc[0],
        mode_results["critical_load"].iloc[1],
    )


@pytest.mark.parametrize(("field", "literal"), [
    ("axial_force", "1.0e6"),
    ("magnitude", "-1.0e3"),
    ("euler_tolerance", "1e-3"),
    ("length", "3E0"),
    ("effective_length_factor", "1e0"),
    ("rho", "7.85e3"),
    ("x", "0e0"),
    ("y", "0e0"),
    ("num_modes", "3e0"),
])
def test_scientific_yaml_beam_inputs(tmp_path, field, literal):
    from digitalmodel.infrastructure.config.framework import ConfigLoader
    from digitalmodel.structural.fe.elastic_buckling_workflow import router

    source = BASE_BEAM.read_text()
    key = f"{field}: "
    original = next(line.strip() for line in source.splitlines() if line.strip().startswith(key))
    case = tmp_path / "beam.yml"
    case.write_text(source.replace(original, key + literal, 1))
    cfg = ConfigLoader().load(case)
    cfg["elastic_buckling"]["output_dir"] = str(tmp_path)
    result = router(cfg)["elastic_buckling"]
    # Pinned column, eight elements. Compare with Euler and check load scaling.
    euler = math.pi**2 * 210e9 * 8.1e-6 / 3**2
    assert result["first_critical_load"] == pytest.approx(euler, rel=1e-4)
    reference = 1e6 if field == "axial_force" else 1.0
    assert result["axial_reference_load"] == reference
    assert result["first_load_factor"] == pytest.approx(euler / reference, rel=1e-4)
    assert result["num_modes"] == 3


def test_scientific_notation_keeps_beam_input_limits(tmp_path):
    from digitalmodel.infrastructure.config.framework import ConfigLoader
    from digitalmodel.structural.fe.elastic_buckling_workflow import router

    cfg = ConfigLoader().load(BASE_BEAM)
    beam = cfg["elastic_buckling"]
    beam["output_dir"] = str(tmp_path)
    for record, field, literal in (
        (beam, "axial_force", "-1e3"),
        (beam, "num_modes", "1.5e0"),
        (beam, "num_modes", "101e0"),
        (beam["reference"], "length", "0e0"),
        (beam["reference"], "effective_length_factor", "1e999"),
        (beam["reference"], "euler_tolerance", "-1e-3"),
        (beam["loads"][0], "magnitude", "1e999"),
        (beam["loads"][0], "magnitude", "1e+"),
        (beam["material"], "rho", "1e2 kg"),
        (beam["elements"][0], "I", "-1e-6"),
        (beam["nodes"][0], "x", "1e999"),
    ):
        original = record[field]
        record[field] = literal
        with pytest.raises((TypeError, ValueError)):
            router(cfg)
        record[field] = original
