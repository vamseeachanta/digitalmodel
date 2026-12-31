"""Regression tests for the GoM tieback spec-to-modular pipeline (#602, #603).

Locks the path:

    domain spec.yml -> jumper calculations -> build_modular_spec()
        -> ProjectInputSpec -> ModularModelGenerator -> master.yml/includes

Runs green on unlicensed Linux: no OrcFxAPI import or license is required
anywhere in this path (generation is pure YAML emission).

CI command:
    uv run pytest tests/solvers/orcaflex/modular_generator/test_gom_tieback_jumper_pipeline.py -q
"""
from pathlib import Path

import pytest
import yaml
from pydantic import ValidationError

from digitalmodel.marine_ops.installation.jumper_to_modular_spec import (
    LT_BUOY,
    LT_COATED,
    LT_CONNECTOR,
    LT_STRAKE,
    build_line_types,
    build_modular_spec,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema.root import ProjectInputSpec
from digitalmodel.solvers.orcaflex.yaml_validator import validate_orcaflex_yaml

REPO_ROOT = Path(__file__).resolve().parents[4]
SPEC_DIR = REPO_ROOT / "docs/domains/orcaflex/subsea/jumper/installation"
GOM_TIEBACK = ["gom_tieback_mf_plet", "gom_tieback_plet_plem"]

# 27 sections totalling 71.6417 m of pipe + 2 x 1.3 m connectors.
EXPECTED_SECTIONS = 27
EXPECTED_TOTAL_M = 74.242


def _spec_path(name: str) -> Path:
    return SPEC_DIR / name / "spec.yml"


def _sections(data: dict) -> list:
    props = data["generic"]["lines"][0]["properties"]
    key = next(k for k in props if k.startswith("LineType,"))
    return props[key]


@pytest.mark.parametrize("name", GOM_TIEBACK)
def test_domain_spec_is_not_directly_generator_ready(name):
    """Negative guard from #602: the domain spec is a calculation spec, not a
    ProjectInputSpec — direct validation must fail with the model-type error."""
    raw = yaml.safe_load(_spec_path(name).read_text())
    with pytest.raises(ValidationError, match="pipeline.*riser.*mooring.*generic"):
        ProjectInputSpec(**raw)


@pytest.mark.parametrize("name", GOM_TIEBACK)
def test_build_modular_spec_is_generator_ready(name):
    data = build_modular_spec(str(_spec_path(name)))

    sections = _sections(data)
    assert len(sections) == EXPECTED_SECTIONS
    assert sum(row[1] for row in sections) == pytest.approx(EXPECTED_TOTAL_M, abs=0.01)

    # every section line type resolves to a definition
    type_names = {lt["name"] for lt in data["generic"]["line_types"]}
    assert {row[0] for row in sections} <= type_names
    assert type_names == {LT_COATED, LT_STRAKE, LT_BUOY, LT_CONNECTOR}

    # environment carried over from the domain spec — assert via the parsed
    # model, NOT the input dict: the Waves before-validator mutates the
    # caller's dict (flat keys are popped into trains[0]). Expected values
    # come from each domain spec itself (plet_plem has no metocean wave
    # block yet, pending #480 workbook verification).
    domain = yaml.safe_load(_spec_path(name).read_text())
    wave_in = domain.get("environment", {}).get("metocean", {}).get("wave", {})
    spec = ProjectInputSpec(**data)  # must not raise
    assert spec.generic is not None
    assert spec.environment.water.depth == domain["environment"]["water"]["depth"]
    assert spec.environment.waves.height == float(wave_in.get("significant", 0))


@pytest.mark.parametrize("name", GOM_TIEBACK)
def test_generation_writes_master_and_includes(name, tmp_path):
    data = build_modular_spec(str(_spec_path(name)))
    spec_file = tmp_path / "spec.yml"
    spec_file.write_text(yaml.safe_dump(data, sort_keys=False))

    out_dir = tmp_path / "model"
    ModularModelGenerator(spec_file).generate(out_dir)

    assert (out_dir / "master.yml").exists()
    assert (out_dir / "inputs/parameters.yml").exists()
    assert (out_dir / "includes/20_generic_objects.yml").exists()

    for f in sorted(out_dir.rglob("*.yml")):
        parsed = yaml.safe_load(f.read_text())  # must parse
        assert parsed is not None
        result = validate_orcaflex_yaml(f)
        errors = [i.message for i in result.errors]
        assert not errors, f"{f.relative_to(out_dir)}: {errors}"

    # master references only includes that exist
    for entry in yaml.safe_load((out_dir / "master.yml").read_text()):
        assert (out_dir / entry["includefile"]).exists()

    # generated model carries the 27 jumper sections
    objects = yaml.safe_load(
        (out_dir / "includes/20_generic_objects.yml").read_text()
    )
    line = objects["Lines"][0]
    key = next(k for k in line if k.startswith("LineType,"))
    assert len(line[key]) == EXPECTED_SECTIONS
    lt_names = {lt["Name"] for lt in objects["LineTypes"]}
    assert {row[0] for row in line[key]} <= lt_names


def test_configurations_currently_identical_pending_workbook():
    """PLET-PLEM segment lengths still mirror MF-PLET (KNOWN_JUMPER_CONFIGS
    TODO pending workbook verification, #480/#481). This test documents the
    sameness per #602 acceptance; when #480 lands distinct lengths, flip the
    assertion to inequality."""
    a = build_modular_spec(str(_spec_path("gom_tieback_mf_plet")))
    b = build_modular_spec(str(_spec_path("gom_tieback_plet_plem")))
    assert _sections(a) == _sections(b)
    # names stay distinct even while geometry matches
    assert a["metadata"]["name"] != b["metadata"]["name"]


def test_line_type_properties_traceable_to_jumper_lift():
    """Spot-check the physics chain from jumper_lift into the line types."""
    line_types = {lt["name"]: lt for lt in build_line_types()}

    coated = line_types[LT_COATED]
    assert coated["outer_diameter"] == pytest.approx(0.27305)
    assert coated["properties"]["CoatingThickness"] == pytest.approx(0.0762)
    assert coated["properties"]["CoatingMaterialDensity"] == pytest.approx(
        0.97873, abs=1e-4
    )

    # OCS 200-V mass from connector weight/length (1678.5 kg / 1.3 m)
    connector = line_types[LT_CONNECTOR]
    assert connector["mass_per_length"] == pytest.approx(1.29115, abs=1e-4)

    # smeared buoyancy coating spans pipe OD to module hydro OD
    buoy = line_types[LT_BUOY]
    assert buoy["properties"]["CoatingThickness"] == pytest.approx(
        (1.11117 - 0.27305) / 2, abs=1e-4
    )
    # smeared density must be lighter than insulation alone (buoyant kit)
    assert (
        buoy["properties"]["CoatingMaterialDensity"]
        < coated["properties"]["CoatingMaterialDensity"]
    )


_NO_SOLVER_SCRIPT = """
import sys
attempts = []
class SolverImportBlocker:
    def find_spec(self, fullname, path=None, target=None):
        if fullname in {"OrcFxAPI", "OrcFxAPIConfig"}:
            attempts.append(fullname)
            raise ImportError("Licensed solver import refused: " + fullname)
sys.meta_path.insert(0, SolverImportBlocker())
from pathlib import Path
import yaml
from digitalmodel.marine_ops.installation.jumper_to_modular_spec import build_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
data = build_modular_spec(sys.argv[1])
spec_file = Path(sys.argv[2]) / "spec.yml"
spec_file.write_text(yaml.safe_dump(data, sort_keys=False))
ModularModelGenerator(spec_file).generate(Path(sys.argv[2]) / "model")
assert not attempts, attempts
assert "OrcFxAPI" not in sys.modules
"""


@pytest.mark.parametrize("name", GOM_TIEBACK)
def test_spec_to_modular_generation_runs_without_orcfxapi(name, tmp_path):
    """#4643: build_modular_spec and generation run with OrcFxAPI refused.

    A fresh interpreter installs a sys.meta_path finder that refuses OrcFxAPI,
    so an installed licensed API cannot mask a solver import. Adding
    `import OrcFxAPI` to jumper_to_modular_spec.py makes this test fail.
    """
    import os
    import subprocess
    import sys

    environment = os.environ.copy()
    for key in ("GIT_DIR", "GIT_WORK_TREE", "GIT_COMMON_DIR"):
        environment.pop(key, None)
    completed = subprocess.run(
        [sys.executable, "-c", _NO_SOLVER_SCRIPT, str(_spec_path(name)), str(tmp_path)],
        cwd=REPO_ROOT, env=environment, capture_output=True, text=True, timeout=120,
    )
    assert completed.returncode == 0, completed.stderr[-2000:]
    assert (tmp_path / "model" / "master.yml").is_file()


@pytest.fixture
def lift():
    """Synthetic rigid support. The heading turns local +x into global +y."""
    return {
        "vessel_type": {"name": "Test hull", "length": 80},
        "vessel": {
            "name": "Lift vessel", "vessel_type": "Test hull",
            "initial_position": [10, 20, 1],
            "properties": {"Orientation": [0, 0, 90], "PrimaryMotion": "None"},
        },
        "end_a_m": [2, 3, 8],
    }


@pytest.mark.parametrize("name", GOM_TIEBACK)
def test_lift_connections_survive_generation(name, tmp_path, lift):
    from digitalmodel.marine_ops.installation.jumper_input import generate_input

    domain = yaml.safe_load(_spec_path(name).read_text())
    domain["lift"] = lift
    path = tmp_path / "lift.yml"
    path.write_text(yaml.safe_dump(domain))
    output = tmp_path / "model"
    generate_input(path, output)
    objects = yaml.safe_load((output / "includes/20_generic_objects.yml").read_text())
    assert objects["VesselTypes"][0]["Name"] == "Test hull"
    vessel, = objects["Vessels"]
    assert vessel["VesselType"] == "Test hull"
    assert vessel["InitialPosition"] == [10, 20, 1]
    assert vessel["Orientation"] == [0, 0, 90]
    line, = objects["Lines"]
    a, b = line[next(key for key in line if key.startswith("Connection,"))]
    assert a[0] == b[0] == vessel["Name"] == "Lift vessel"
    assert a[1:4] == [2, 3, 8]
    # Both retained input splines span 34.704 m and drop 4.3434 m.
    # Translate the same shape, then rotate (x,y) to (-y,x) about (10,20).
    assert b[1:4] == pytest.approx([36.704, 3, 3.6566])
    spline = line[next(key for key in line if key.startswith("SplineControlPointX,"))]
    assert spline[0] == pytest.approx([7, 22, 9])
    assert spline[-1] == pytest.approx([7, 56.704, 4.6566])


@pytest.mark.parametrize("error", ["end_a_m", "vessel_type", "Orientation", "initial_position"])
def test_incomplete_lift_never_falls_back_to_fixed_hubs(tmp_path, lift, error):
    if error == "end_a_m":
        del lift[error]
    elif error == "Orientation":
        lift["vessel"]["properties"][error] = [0, 0, float("nan")]
    else:
        lift["vessel"][error] = "unknown"
    path = tmp_path / "lift.yml"
    path.write_text(yaml.safe_dump({"metadata": {}, "environment": {}, "pipe": {}, "lift": lift}))
    with pytest.raises(ValueError, match=error):
        build_modular_spec(path)


@pytest.mark.parametrize("bad", [True, "80", 0, -1, float("nan"), float("inf")])
def test_lift_refuses_invalid_vessel_length(tmp_path, lift, bad):
    lift["vessel_type"]["length"] = bad
    path = tmp_path / "lift.yml"
    path.write_text(yaml.safe_dump(dict(metadata={}, environment={}, pipe={}, lift=lift)))
    with pytest.raises(ValueError, match="length"):
        build_modular_spec(path)


@pytest.mark.parametrize("value", [1e308, 10**400], ids=["float", "int"])
def test_lift_refuses_unrepresentable_translation(tmp_path, lift, value):
    lift["end_a_m"][2] = value
    lift["vessel"]["initial_position"][2] = value
    path = tmp_path / "lift.yml"
    path.write_text(yaml.safe_dump(dict(metadata={}, environment={}, pipe={}, lift=lift)))
    with pytest.raises(ValueError, match="lift"):
        build_modular_spec(path)


def test_lift_translation_must_preserve_profile(tmp_path, lift):
    # At this origin a 34.704 m displacement rounds to zero.
    lift["end_a_m"][0] = 1e308
    path = tmp_path / "lift.yml"
    path.write_text(yaml.safe_dump(dict(metadata={}, environment={}, pipe={}, lift=lift)))
    with pytest.raises(ValueError, match="collapse"):
        build_modular_spec(path)
