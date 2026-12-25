"""AQWA and OrcaFlex exports use their z-up vessel axes (#6245).

The calculator's axes are +x forward, +y starboard and yaw positive
bow-to-starboard, which is right-handed only with +z down. Ansys AQWA help
(Axes Systems) and Orcina OrcaFlex help (Coordinate systems) give vessel axes
that are right-handed with +z up, +x forward and so +y to port. A 180 degree
rotation about x maps one frame to the other: (Fx, Fy, Mz) -> (Fx, -Fy, -Mz).
Worked by hand for surge +1 N, sway +2 N and yaw +3 N m: AQWA and OrcaFlex
receive +1 N, -2 N and -3 N m.
"""

import json

import pytest

from digitalmodel.hydrodynamics.passing_ship.exporters import ResultExporter

MODULE_AXES = {"surge": 1.0, "sway": 2.0, "yaw": 3.0}
Z_UP_AXES = (1.0, -2.0, -3.0)


def test_aqwa_writes_fy_and_mz_negated(tmp_path):
    path = tmp_path / "forces.dat"
    ResultExporter(MODULE_AXES).to_aqwa_format(path)
    lines = path.read_text().splitlines()
    forc = [float(v) for v in next(line for line in lines if line.startswith("FORC")).split()[1:]]
    momt = [float(v) for v in next(line for line in lines if line.startswith("MOMT")).split()[1:]]
    assert forc == [Z_UP_AXES[0], Z_UP_AXES[1], 0.0]
    assert momt == [0.0, 0.0, Z_UP_AXES[2]]
    assert "+Y port" in path.read_text()


@pytest.mark.parametrize("results", [MODULE_AXES, [MODULE_AXES, MODULE_AXES]])
def test_orcaflex_writes_sway_and_yaw_negated(tmp_path, results):
    path = tmp_path / "forces.json"
    ResultExporter(results).to_orcaflex_format(path)
    data = json.loads(path.read_text())
    history = data["TimeHistories"]
    assert set(history["SurgeForce"]) == {Z_UP_AXES[0]}
    assert set(history["SwayForce"]) == {Z_UP_AXES[1]}
    assert set(history["YawMoment"]) == {Z_UP_AXES[2]}
    assert "+y port" in data["Axes"]


def test_conventions_table_names_port_for_both_programs():
    from pathlib import Path

    import digitalmodel.hydrodynamics.passing_ship as package

    text = (Path(package.__file__).parent / "CONVENTIONS.md").read_text()
    row = next(line for line in text.splitlines() if line.startswith("| +y (stbd)"))
    assert row.count("+y (port)") == 2, row
