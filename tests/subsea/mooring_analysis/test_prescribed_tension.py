"""Grounded catenary and prescribed-offset checks."""

import json
from dataclasses import replace

import pytest
from click.testing import CliRunner

from digitalmodel.subsea.mooring_analysis.cli import cli
from digitalmodel.subsea.mooring_analysis.designer import MooringDesigner
from digitalmodel.subsea.mooring_analysis.models import (
    CHAIN_R3_84MM, AnchorProperties, MooringLine, MooringSystem, MooringType, VesselParticulars,
)
from digitalmodel.subsea.mooring_analysis.chock_schematic import chock_schematic_svg


def design(*args):
    return CliRunner().invoke(cli, ["design", "--system-type", "calm", "--water-depth", "110", *args])


@pytest.mark.parametrize("args,field", [
    (["--pretension", "4000"], "pretension"),
    (["--n-lines", "1", "--check-damaged"], "remaining"),
    (["--current-speed", "inf"], "current_speed"),
    (["--wind-speed", "-1"], "wind_speed"),
    (["--wave-hs", "nan"], "wave_hs"),
])
def test_invalid_design(args, field):
    result = design(*args)
    assert result.exit_code != 0 and field in result.output


@pytest.fixture
def designer():
    # H = 500 kN, w = 1.42245 kN/m. X = L - s + a acosh(1 + z/a).
    segment = replace(CHAIN_R3_84MM, length=250, mbl=5000)
    line = MooringLine("A", [segment, replace(segment)],
                       AnchorProperties("drag", 4000, (475.85446, 0, -100)), (0, 0, 0))
    vessel = VesselParticulars("tanker", 300, 50, 15, 100000, 4000)
    return MooringDesigner(MooringSystem(MooringType.CALM, 100, [line], vessel))


def test_unknown_segment_strength(designer):
    line = designer.system.lines[0]
    line.segments[1].mbl = float("nan")
    with pytest.raises(ValueError, match="mbl|MBL"):
        designer.analyze_line_tension(line, (0, 0, 0))


def test_fixed_offset_survivor(tmp_path):
    path = tmp_path / "result.json"
    result = design("--n-lines", "2", "--check-damaged", "--pretension", "0", "-o", str(path))
    assert result.exit_code == 0, result.output
    rows = json.loads(path.read_text())["results"]
    # T = 1.5 * (59.241 + 1.42245 * 100) kN for the same reach and rise.
    assert [r["max_tension"] for r in rows] == [302.23] * 3


@pytest.mark.parametrize("ea", [0, -850000])
def test_elastic_stiffness(designer, ea):
    line = replace(CHAIN_R3_84MM, length=500, ea=ea)
    result = designer.analyzer.solve_catenary(line, 500)
    with pytest.raises(ValueError, match="EA"):
        designer.analyzer.calculate_stiffness(line, result)


@pytest.mark.parametrize("factor", [0, -1, 0.5])
def test_amplification(designer, factor):
    line = designer.system.lines[0]
    with pytest.raises(ValueError, match="dynamic_factor"):
        designer.analyze_line_tension(line, (0, 0, 0), factor)
    assert designer.analyze_line_tension(line, (0, 0, 0)) == pytest.approx(642.245, abs=0.001)


def test_bulwark_attribution():
    svg = chock_schematic_svg(bulwark_m=0.8)
    assert "bulwark 0.8 m" in svg and "ICLL" in svg and "1.0 m" in svg
