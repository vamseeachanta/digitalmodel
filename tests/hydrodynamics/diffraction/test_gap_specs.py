"""OrcaWave gap-spec use-case templates convert offline (issue #953).

Each of the three example workflows under ``examples/workflows/`` exercises one
partial OrcaWave option (mean drift, field points, control surface). This suite
proves they are real, valid ``DiffractionSpec`` files that convert to an
OrcaWave model fully offline (no license): ``SpecConverter.validate()`` returns
no issues, ``convert(solver="orcawave")`` produces a ``.yml``, and the
option-specific token actually appears in the generated OrcaWave YAML.
"""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.spec_converter import SpecConverter
from digitalmodel.usecase_registry import load_usecases

EXAMPLES_DIR = Path(__file__).parents[3] / "examples" / "workflows"

MEAN_DRIFT_SPEC = EXAMPLES_DIR / "orcawave-mean-drift" / "spec.yml"
FIELD_POINTS_SPEC = EXAMPLES_DIR / "orcawave-field-points" / "spec.yml"
CONTROL_SURFACE_SPEC = EXAMPLES_DIR / "orcawave-control-surface" / "spec.yml"
TANDEM_SPEC = EXAMPLES_DIR / "orcawave-tandem" / "spec.yml"

ALL_SPECS = [MEAN_DRIFT_SPEC, FIELD_POINTS_SPEC, CONTROL_SURFACE_SPEC]


def _convert_offline(spec_path: Path, output_dir: Path) -> str:
    """Validate + convert a spec to OrcaWave; return the generated YAML text."""
    converter = SpecConverter(spec_path)
    assert converter.validate() == []
    generated = converter.convert(solver="orcawave", output_dir=output_dir)
    assert generated.suffix == ".yml"
    assert generated.is_file()
    return generated.read_text()


@pytest.mark.parametrize("spec_path", ALL_SPECS, ids=lambda p: p.parent.name)
def test_gap_spec_exists_validates_and_converts(spec_path, tmp_path):
    """Every gap-spec template exists, validates clean, and converts offline."""
    assert spec_path.is_file(), f"missing example spec: {spec_path}"
    text = _convert_offline(spec_path, tmp_path)
    assert "SolveType" in text


def test_mean_drift_spec_emits_mean_drift_solve_type(tmp_path):
    text = _convert_offline(MEAN_DRIFT_SPEC, tmp_path)
    assert (
        "SolveType: Potential and source + mean drift "
        "(momentum conservation)" in text
    )


def test_field_points_spec_emits_field_point_group(tmp_path):
    text = _convert_offline(FIELD_POINTS_SPEC, tmp_path)
    # Combined-key convention used by the OrcaWave backend (#501).
    assert "FieldPointX, FieldPointY, FieldPointZ" in text
    assert "DetectAndSkipFieldPointsInsideBodies" in text


def test_control_surface_spec_emits_control_surface_mesh(tmp_path):
    text = _convert_offline(CONTROL_SURFACE_SPEC, tmp_path)
    # control_surface removal turns interior panels off and references the
    # control-surface mesh by basename.
    assert "BodyAddInteriorSurfacePanels: No" in text
    assert "BodyControlSurfaceMeshFileName: control_surface.gdf" in text


def test_tandem_spec_has_two_independent_bodies_along_x():
    """Tandem preparation (#942): two named bodies, separated along x only."""
    assert TANDEM_SPEC.is_file(), f"missing example spec: {TANDEM_SPEC}"
    bodies = DiffractionSpec.from_yaml(TANDEM_SPEC).get_bodies()
    assert len(bodies) == 2
    names = [body.vessel.name for body in bodies]
    assert len(set(names)) == 2
    lead, trail = (body.position for body in bodies)
    assert lead[0] != trail[0] and lead[1:] == trail[1:]
    assert abs(lead[0] - trail[0]) > 1.0  # unit boxes do not overlap
    assert all(body.connection_parent is None for body in bodies)
    assert all(body.vessel.geometry.symmetry == "none" for body in bodies)


def test_tandem_spec_converts_offline_with_both_bodies(tmp_path):
    text = _convert_offline(TANDEM_SPEC, tmp_path)
    for body in DiffractionSpec.from_yaml(TANDEM_SPEC).get_bodies():
        assert body.vessel.name in text
    assert text.count("BodyMeshFileName: unit_box.gdf") == 2


def test_tandem_mesh_is_a_byte_copy_of_the_unit_box():
    source = EXAMPLES_DIR.parents[0] / "hydrodynamics" / "diffraction" / "unit_box_rao" / "unit_box.gdf"
    assert (TANDEM_SPEC.parent / "unit_box.gdf").read_bytes() == source.read_bytes()


def test_tandem_registry_row_is_ready_offline_preparation():
    row = {case.id: case for case in load_usecases()}["orcawave-tandem-multibody"]
    assert row.template == "examples/workflows/orcawave-tandem/spec.yml"
    assert row.readiness == "ready"
    assert "dry_run" in row.notes
    assert "no native solve qualified" in row.notes


def test_tandem_emitted_bodies_keep_names_and_positions(tmp_path):
    """Plan step 4: the generated model carries both bodies at their positions."""
    emitted = yaml.safe_load(_convert_offline(TANDEM_SPEC, tmp_path))
    bodies = {body["BodyName"]: body["BodyMeshPosition"] for body in emitted["Bodies"]}
    assert bodies == {"UnitBoxLead": [0.0, 0.0, 0.0], "UnitBoxTrail": [3.0, 0.0, 0.0]}
