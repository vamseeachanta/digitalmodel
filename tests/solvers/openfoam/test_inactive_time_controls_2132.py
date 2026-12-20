"""OpenFOAM writers omit Courant caps that a fixed time step ignores (#2132).

Basis: OpenCFD OpenFOAM v2312 readTimeControls.H lines 35-42 and setDeltaT.H,
as cited in effective_time_controls (docs/domains/openfoam/effective-time-controls.md,
Table 1): with adjustTimeStep no, deltaT is used and maxCo/maxDeltaT are
inactive. Expected values are the supplied inputs, unconverted. No solver run.
"""

from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

import pytest

from digitalmodel.solvers.openfoam.case_builder import OpenFOAMCaseBuilder
from digitalmodel.solvers.openfoam.case_definition import (
    CaseDefinitionError,
    parse_case_request,
)
from digitalmodel.solvers.openfoam.models import CaseType, OpenFOAMCase, SolverConfig

from .test_case_definition import _authored_request, _build, _control_dict

ROOT = Path(__file__).resolve().parents[3]
_spec = importlib.util.spec_from_file_location(
    "kcs_actuator_disk_2132", ROOT / "src/digitalmodel/solvers/openfoam/kcs_actuator_disk.py"
)
disk = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = disk
_spec.loader.exec_module(disk)


def _entries(text: str) -> dict[str, str]:
    entries = {}
    for line in text.splitlines():
        parts = line.strip().rstrip(";").split(None, 1)
        if line.strip().endswith(";") and len(parts) == 2:
            entries.setdefault(parts[0], parts[1])
    return entries


# ------------------------------------------------------------ SolverConfig
def test_fixed_step_control_dict_omits_max_co():
    """pimpleFoam, deltaT 0.005, adjustable false: deltaT 0.005 kept, no maxCo."""
    fixed = SolverConfig(solver_name="pimpleFoam", delta_t=0.005, max_co=0.9)
    cd = fixed.to_control_dict()
    assert cd["deltaT"] == 0.005
    assert cd["adjustTimeStep"] == "no"
    assert "maxCo" not in cd
    adjusted = SolverConfig(solver_name="pimpleFoam", delta_t=0.005,
                            adjustable_time_step=True, max_co=0.9)
    assert adjusted.to_control_dict()["maxCo"] == 0.9


def test_builder_writes_max_co_only_when_the_step_adjusts(tmp_path):
    """VIV (pimpleFoam) default: deltaT 0.01 fixed, maxCo absent.

    SLOSHING (interFoam) is forced to adjustTimeStep yes (#1959): maxCo 0.9,
    maxAlphaCo 0.9 and maxDeltaT 0.01 are written, in the order of main.
    """
    viv = OpenFOAMCaseBuilder(OpenFOAMCase.for_case_type(CaseType.VIV, name="viv")).build(tmp_path)
    entries = _entries((viv / "system/controlDict").read_text())
    assert (entries["deltaT"], entries["adjustTimeStep"]) == ("0.01", "no")
    assert "maxCo" not in entries and "maxDeltaT" not in entries
    vof = OpenFOAMCaseBuilder(
        OpenFOAMCase.for_case_type(CaseType.SLOSHING, name="vof")
    ).build(tmp_path)
    entries = _entries((vof / "system/controlDict").read_text())
    assert [(k, entries[k]) for k in ("adjustTimeStep", "maxCo", "maxAlphaCo", "maxDeltaT")] == [
        ("adjustTimeStep", "yes"), ("maxCo", "0.9"), ("maxAlphaCo", "0.9"), ("maxDeltaT", "0.01"),
    ]
    keys = list(entries)
    assert keys.index("adjustTimeStep") + 1 == keys.index("maxCo")


# --------------------------------------------------------- case definition
def _viv_request(**time):
    request = _authored_request()
    authored = request["case_definition"]["authored"]
    authored.update(case_type="viv", solver="pimpleFoam")
    authored.pop("fill")
    request["execution"]["run_set_fields"] = False
    authored["time"].update(time)
    return request


def test_fixed_step_case_definition_refuses_max_co():
    with pytest.raises(CaseDefinitionError, match="time.max_co has no effect"):
        parse_case_request(_viv_request(adjustable_time_step=False, max_co=0.5))


def test_fixed_step_case_definition_without_max_co_builds(tmp_path):
    """deltaT 0.002 s fixed: written deltaT 0.002, adjustTimeStep no, no maxCo."""
    request = _viv_request(adjustable_time_step=False)
    del request["case_definition"]["authored"]["time"]["max_co"]
    entries = _control_dict(_build(request, tmp_path))
    assert (entries["deltaT"], entries["adjustTimeStep"]) == ("0.002", "no")
    assert "maxCo" not in entries


def test_adjusted_case_definition_still_requires_max_co():
    request = _viv_request(adjustable_time_step=True)
    del request["case_definition"]["authored"]["time"]["max_co"]
    with pytest.raises(CaseDefinitionError, match="missing required key .*time.max_co"):
        parse_case_request(request)


def test_vof_case_definition_refuses_fixed_step_request():
    """interFoam is always written with adjustTimeStep yes (#1959)."""
    request = _authored_request()
    request["case_definition"]["authored"]["time"]["adjustable_time_step"] = False
    with pytest.raises(CaseDefinitionError, match="adjustable_time_step false has no effect for interFoam"):
        parse_case_request(request)


# ------------------------------------------------------------ KCS segment
def test_kcs_segment_control_dict_writes_only_active_step_controls():
    """Segment 1: endTime 0.001 s, deltaT 0.0005 s (two steps), fixed step.

    maxCo and maxDeltaT are inactive and absent; maxAlphaCo 0.5 stays (read by
    alphaCourantNo.H; start-up without it is not established).
    """
    text = disk.control_dictionary(0.001, 0.0005)
    entries = _entries(text)
    assert (entries["endTime"], entries["deltaT"], entries["adjustTimeStep"]) == (
        "0.001", "0.0005", "no")
    assert 0.001 / 0.0005 == pytest.approx(2)
    assert "maxCo" not in entries and "maxDeltaT" not in entries
    assert entries["maxAlphaCo"] == "0.5"
