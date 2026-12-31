"""CAD-to-CFD pipeline: config schema and staged orchestrator (#6966, part of #155).

No solver is called here; stage callables are injected. ``adapters`` holds the
geometry (FreeCAD) and mesh (gmsh) stage adapters (#9053); OpenFOAM solve and
post adapters are later slices of #155.
"""

from .pipeline import (
    STAGE_ORDER,
    Artifact,
    PipelineResult,
    load_config,
    run_pipeline,
)

__all__ = ["STAGE_ORDER", "Artifact", "PipelineResult", "load_config", "run_pipeline"]
