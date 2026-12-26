# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Check a STEP file's B-rep validity, solid count, bounding box and volume.

The OpenCASCADE kernel comes from the optional ``cad`` extra (cadquery-ocp,
imported as ``OCP``). The STEP reader scales
coordinates to metres from the file's own length unit, so no caller unit is
accepted. A valid B-rep proves topology only: geometric fidelity to a source
design is not established by this check.
"""

import os
from dataclasses import dataclass
from pathlib import Path

from digitalmodel.common import validate

from .models import CadReadError, Point3D


@dataclass(frozen=True)
class StepCheck:
    """Kernel check of one STEP file; lengths in m and volume in m3.

    ``free_face_count`` counts faces that belong to no solid (surface bodies,
    construction faces, open or closed shells). They are excluded from
    ``volume_m3`` but included in the bounding box.
    """

    valid: bool
    solid_count: int
    bbox_min_m: Point3D
    bbox_max_m: Point3D
    volume_m3: float
    free_face_count: int = 0


def _source(path: object) -> Path:
    if isinstance(path, bool) or not isinstance(path, (str, os.PathLike)):
        raise TypeError(f"STEP path must be str or os.PathLike, got {type(path).__name__}")
    source = Path(path)
    if not os.fspath(path) or not source.is_file():
        raise CadReadError("STEP file not found")
    return source


def read_solid_shape(source: Path):
    """Read ``source`` into one OpenCASCADE shape in metres holding a solid."""
    try:
        import OCP  # noqa: F401  # the package itself, even with submodules cached
        from OCP.IFSelect import IFSelect_RetDone
        from OCP.Interface import Interface_Static
        from OCP.STEPControl import STEPControl_Controller, STEPControl_Reader
        from OCP.TopAbs import TopAbs_SOLID
        from OCP.TopExp import TopExp_Explorer
    except ImportError:
        raise ImportError("STEP checks require digitalmodel[cad]") from None

    STEPControl_Controller.Init_s()
    previous = Interface_Static.CVal_s("xstep.cascade.unit")
    try:
        # The reader converts from the file's declared unit to this unit.
        Interface_Static.SetCVal_s("xstep.cascade.unit", "M")
        reader = STEPControl_Reader()
        if reader.ReadFile(str(source)) != IFSelect_RetDone:
            raise CadReadError("STEP file cannot be read")
        if reader.TransferRoots() < 1:
            raise CadReadError("STEP file has no transferable shape")
        shape = reader.OneShape()
    finally:
        Interface_Static.SetCVal_s("xstep.cascade.unit", previous)
    if shape.IsNull():
        raise CadReadError("STEP file has no transferable shape")
    if not TopExp_Explorer(shape, TopAbs_SOLID).More():
        raise CadReadError("STEP file contains no solid")
    return shape


def check_step(path: str | os.PathLike[str]) -> StepCheck:
    """Read ``path`` with OpenCASCADE and report validity, extent and volume.

    Accepted input: a ``str`` or ``os.PathLike`` naming an existing file. Any
    other type (bool, None, numbers, bytes) raises ``TypeError``. A missing
    file, unreadable or malformed STEP text, a file with no solid, or a
    non-finite kernel result raises ``CadReadError``. A missing kernel raises
    ``ImportError`` naming ``digitalmodel[cad]``.

    The bounding box is the optimal geometric extent of the whole shape,
    free faces included (no triangulation; some curved surfaces such as a
    torus are padded outward by up to about 0.1 um). Volume is the sum of the
    kernel's volume integral over each solid; faces outside any solid are
    not integrated, because their term is arbitrary and depends on position,
    and are counted in ``free_face_count`` instead. Coincident solids are each
    counted, so overlaps add. A file without any solid is refused.
    """
    shape = read_solid_shape(_source(path))
    try:
        from OCP.Bnd import Bnd_Box
        from OCP.BRepBndLib import BRepBndLib
        from OCP.BRepCheck import BRepCheck_Analyzer
        from OCP.BRepGProp import BRepGProp
        from OCP.GProp import GProp_GProps
        from OCP.TopAbs import TopAbs_FACE, TopAbs_SOLID
        from OCP.TopExp import TopExp_Explorer
    except ImportError:
        raise ImportError("STEP checks require digitalmodel[cad]") from None

    solids = 0
    volume_sum = 0.0
    explorer = TopExp_Explorer(shape, TopAbs_SOLID)
    while explorer.More():
        solids += 1
        props = GProp_GProps()
        BRepGProp.VolumeProperties_s(explorer.Current(), props)
        volume_sum += props.Mass()
        explorer.Next()
    free_faces = 0
    explorer = TopExp_Explorer(shape, TopAbs_FACE, TopAbs_SOLID)
    while explorer.More():
        free_faces += 1
        explorer.Next()

    box = Bnd_Box()
    BRepBndLib.AddOptimal_s(shape, box, False, False)
    if box.IsVoid():
        raise CadReadError("STEP solid has no bounding box")
    corner_min, corner_max = box.CornerMin(), box.CornerMax()
    try:
        low = tuple(validate.finite("bounding box", corner_min.Coord(i)) for i in (1, 2, 3))
        high = tuple(validate.finite("bounding box", corner_max.Coord(i)) for i in (1, 2, 3))
        volume = validate.finite("volume", volume_sum)
    except ValueError:
        raise CadReadError("STEP kernel result is not finite") from None
    return StepCheck(
        valid=bool(BRepCheck_Analyzer(shape).IsValid()),
        solid_count=solids,
        bbox_min_m=low,
        bbox_max_m=high,
        volume_m3=volume,
        free_face_count=free_faces,
    )
