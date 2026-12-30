"""Riser contents pressure reaches the emitted line; non-zero flow rate is refused (#3983).

``RiserContents.pressure`` and ``flow_rate`` were validated and then dropped:
only ``ContentsDensity`` was emitted. The solver default for an omitted
``ContentsPressure`` is not established. Assuming zero reference gauge
pressure, contents of density 0.8 te/m3 at 100 m below the reference level
give 784.53 kPa gauge under gravity of 9.80665 m/s2 (Orcina, Line data, Contents).

For a 15000 kPa internal pressure increase at fixed strain and external
pressure, the wall tension change is 2 nu times the pressure change times
the internal area. Subtract the pressure-area product for the effective
tension change (Orcina, Line theory, Calculation stage 1, Tension forces).
The template and SCR examples use the bore and stress bore respectively.

* nu=0.5, ID=0.254 m: wall +760.06 kN, effective +0.00 kN
* nu=0.3, ID=0.2223 m: wall +349.31 kN, effective -232.87 kN

All pressures, densities and flow rates below are synthetic sentinel inputs,
not design values.  The tests establish scalar transfer from the schema to the
emitted line.  The schema states kPa, and 1 kPa = 1 kN/m2 is the pressure unit
of the OrcaFlex SI system (kN, m); that OrcaFlex interprets the emitted value
as kPa gauge at the intended reference level is a solver-side matter that
needs a licensed load (#3983).
"""

from __future__ import annotations

import copy
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.modular_generator.builders.context import BuilderContext
from digitalmodel.solvers.orcaflex.modular_generator.builders.riser_lines_builder import (
    RiserLinesBuilder,
)
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

REPO = Path(__file__).resolve().parents[4]
TEMPLATE = REPO / "docs/domains/orcaflex/library/templates/riser_catenary/spec.yml"
NATIVE = REPO / (
    "docs/domains/orcaflex/examples/modular/A01/A01 Lazy wave riser/includes/07_lines.yml"
)


def _line(pressure: float, flow_rate: float = 0.0) -> dict:
    data = yaml.safe_load(TEMPLATE.read_text(encoding="utf-8"))
    data = copy.deepcopy(data)
    data["riser"]["lines"][0]["contents"] = {
        "density": 0.8, "pressure": pressure, "flow_rate": flow_rate,
    }
    spec = ProjectInputSpec(**data)
    return RiserLinesBuilder(spec, BuilderContext()).build()["Lines"][0]


def test_contents_pressure_is_emitted_in_kpa():
    """Sentinel 15000 kPa (15000 kN/m2) and density 0.8 te/m3 pass through."""
    line = _line(pressure=15000.0)
    assert line["ContentsDensity"] == 0.8
    assert line["ContentsPressure"] == 15000.0


def test_zero_pressure_is_emitted_explicitly():
    assert _line(pressure=0.0)["ContentsPressure"] == 0.0


def test_contents_data_names_match_native_example():
    native = yaml.safe_load(NATIVE.read_text(encoding="utf-8"))["Lines"][0]
    line = _line(pressure=100.0)
    contents_keys = {k for k in line if k.startswith("Contents")}
    assert contents_keys <= set(native)


def test_nonzero_flow_rate_fails_closed():
    """The schema states m/s; OrcaFlex flow rate is a mass flow rate and no
    conversion is specified, so a non-zero value is refused rather than
    emitted or dropped."""
    with pytest.raises(ValueError, match="flow_rate"):
        _line(pressure=100.0, flow_rate=1.5)


def test_pressure_reference_height_is_not_emitted():
    """The reference height stays at the OrcaFlex default; the generator does
    not invent one. Which height the default denotes needs a licensed load."""
    line = _line(pressure=15000.0)
    assert "ContentsPressureRefZ" not in line


def test_zero_flow_rate_is_accepted_and_not_emitted():
    line = _line(pressure=100.0, flow_rate=0.0)
    assert "ContentsFlowRate" not in line


@pytest.mark.parametrize("path", [
    TEMPLATE,
    REPO / "docs/domains/orcaflex/library/campaigns/generic-scr-slwr/scr/spec.yml",
])
def test_documented_fixed_strain_comparators(path):
    """Orcina line theory, calculation stage 1, tension forces."""
    line_type = yaml.safe_load(path.read_text(encoding="utf-8"))["riser"]["line_types"][0]
    diameter = line_type.get("stress_id", line_type["inner_diameter"])
    nu = line_type["poisson_ratio"]
    force = _line(15000)["ContentsPressure"] * math.pi * diameter**2 / 4
    wall = 2 * nu * force
    comparison = (
        f"nu={nu}, ID={diameter} m: wall {wall:+.2f} kN, "
        f"effective {wall - force:+.2f} kN"
    )
    assert comparison in __doc__


def test_documented_head_for_assumed_zero_reference():
    """Orcina line data, contents. SI density in te/m3 and head in m."""
    line = _line(0)
    pressure = line["ContentsPressure"] + line["ContentsDensity"] * 9.80665 * 100
    assert f"{pressure:.2f} kPa gauge" in __doc__
