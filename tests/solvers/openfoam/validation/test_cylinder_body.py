"""#4274 item 44: the Re=100 case carries a cylinder body and a force object."""

from __future__ import annotations

import re

import numpy as np
import pytest

from digitalmodel.solvers.openfoam.validation import CylinderConfig, build_cylinder_case


def _patches(text: str) -> dict[str, str]:
    body = text[text.index("boundaryField"):] if "boundaryField" in text else text[text.index("boundary\n"):]
    return dict(re.findall(r"^\s{4}(\w+)\s*\{\s*type\s+(\w+);", body, flags=re.MULTILINE))


@pytest.fixture(scope="module")
def case(tmp_path_factory):
    return build_cylinder_case(CylinderConfig(), parent_dir=tmp_path_factory.mktemp("cyl"))


def test_mesh_has_cylinder_wall_and_empty_ends(case) -> None:
    mesh = (case / "system" / "blockMeshDict").read_text()
    assert _patches(mesh) == {
        "inlet": "patch", "outlet": "patch", "sides": "patch",
        "cylinder": "wall", "frontAndBack": "empty",
    }
    assert "scale 0.1;" in mesh  # unit-diameter geometry scaled to D = 0.1 m
    arcs = re.findall(r"arc \d+ \d+ \(([-\d.e]+) ([-\d.e]+) [01]\)", mesh)
    assert len(arcs) == 8
    for x, y in arcs:  # arc points lie on the unit-diameter circle
        assert np.hypot(float(x), float(y)) == pytest.approx(0.5, abs=1e-9)
    assert len(re.findall(r"^\s+hex ", mesh, flags=re.MULTILINE)) == 12


def test_fields_match_mesh_patches(case) -> None:
    mesh = _patches((case / "system" / "blockMeshDict").read_text())
    for name in ("U", "p"):
        fields = _patches((case / "0" / name).read_text())
        assert set(fields) == set(mesh), name
        assert fields["frontAndBack"] == "empty"
    assert _patches((case / "0" / "U").read_text())["cylinder"] == "noSlip"
    assert "uniform (0.001 0 0)" in (case / "0" / "U").read_text()


def test_control_dict_writes_cylinder_forces(case) -> None:
    control = (case / "system" / "controlDict").read_text()
    forces = re.search(r"forces1 \{([^}]*)\}", control)
    assert forces, "no forces function object"
    assert "type forces;" in forces.group(1)
    assert "patches (cylinder);" in forces.group(1)
    assert "rhoInf 1000;" in forces.group(1)
    coeffs = re.search(r"forceCoeffs1 \{([^}]*)\}", control).group(1)
    assert "magUInf 0.001;" in coeffs and "Aref 0.01;" in coeffs and "lRef 0.1;" in coeffs


@pytest.mark.parametrize(
    "bad", [float("nan"), float("inf"), 0.0, -0.1, True, np.bool_(True), None, 1j, "0.1"]
)
def test_render_functions_refuse_invalid_inputs(bad) -> None:
    from digitalmodel.solvers.openfoam.validation.cylinder_mesh import (
        render_cylinder_block_mesh, render_cylinder_fields, render_force_functions,
    )

    for call in (
        lambda: render_cylinder_block_mesh(bad),
        lambda: render_cylinder_fields(bad),
        lambda: render_force_functions(bad, 1.0, 1000.0),
        lambda: render_force_functions(0.1, bad, 1000.0),
        lambda: render_force_functions(0.1, 1.0, bad),
    ):
        with pytest.raises((TypeError, ValueError)):
            call()


def test_numpy_integer_diameter_accepted() -> None:
    from digitalmodel.solvers.openfoam.validation.cylinder_mesh import render_cylinder_block_mesh

    assert render_cylinder_block_mesh(np.int32(2)).startswith("scale 2;")


# Header and first row written by OpenFOAM v2606 forces on this case (60 s run).
_V2606_FORCE_DAT = """# Force
# CofR        : (0.000000e+00 0.000000e+00 0.000000e+00)
#
# Time        \ttotal_x total_y total_z\tpressure_x pressure_y pressure_z\tviscous_x viscous_y viscous_z
0.853219       9.735470e-04 2.246132e-08 5.180460e-25 9.398017e-04 2.284192e-08 6.346933e-25 3.374527e-05 -3.805917e-10 -1.166473e-25
"""


def test_force_parser_reads_total_pressure_viscous_layout(tmp_path) -> None:
    from digitalmodel.solvers.openfoam.post_processing import OpenFOAMPostProcessor

    path = tmp_path / "force.dat"
    path.write_text(_V2606_FORCE_DAT)
    fts = OpenFOAMPostProcessor(case_dir=tmp_path).parse_force_file(path)
    assert fts.fx[0] == pytest.approx(9.398017e-04)  # pressure_x
    assert fts.fx_viscous[0] == pytest.approx(3.374527e-05)  # viscous_x
    assert fts.total_fx[0] == pytest.approx(9.735470e-04, rel=1e-6)  # total_x
