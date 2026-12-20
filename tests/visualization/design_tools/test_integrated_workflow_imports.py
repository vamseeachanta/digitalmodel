"""IntegratedWorkflow binds the package's FreeCAD and Blender modules (#4982).

Replaces ``pilot_program/test_case_1_separator.py``, a zero-assert FreeCAD and
Blender demo. Its import of ``integrated_workflow`` hid that the module read
``freecad_integration`` and ``blender_integration`` as top-level names, so
inside the package both were always reported unavailable.
"""

from digitalmodel.visualization.design_tools import (
    blender_integration,
    freecad_integration,
    integrated_workflow,
)

SEPARATOR = {"diameter": 2500, "length": 8000, "thickness": 20}


def test_workflow_uses_the_package_modules():
    assert (
        integrated_workflow.AIDesignAssistant is freecad_integration.AIDesignAssistant
    )
    assert integrated_workflow.FreeCADWorkflow is freecad_integration.FreeCADWorkflow
    assert integrated_workflow.BlenderWorkflow is blender_integration.BlenderWorkflow
    assert (
        integrated_workflow.FREECAD_AVAILABLE is freecad_integration.FREECAD_AVAILABLE
    )
    assert (
        integrated_workflow.BLENDER_EXECUTABLE == blender_integration.BLENDER_EXECUTABLE
    )


def test_vessel_design_fails_closed_without_freecad(tmp_path, monkeypatch):
    monkeypatch.setattr(integrated_workflow, "FREECAD_AVAILABLE", False)
    project = integrated_workflow.IntegratedWorkflow("separator", str(tmp_path / "p"))
    assert project.design_pressure_vessel(SEPARATOR) is False
    step = project.metadata["workflow_history"][-1]
    assert (step["step"], step["status"]) == ("freecad_init", "failed")
    assert step["details"] == {"error": "FreeCAD not available"}
