"""Tessellate the JBC bare-hull IGES set with FreeCAD's OpenCASCADE mesher.

Run with ``freecadcmd`` (FreeCAD 0.21+):

    freecadcmd scripts/cfd/jbc/tessellate_iges.py  # reads env JBC_IGES_DIR, JBC_OUT

The bare hull for the Tokyo 2015 towing cases is hull + spacer + boss + boss
cap (the spacer and boss are mounted in every NMRI configuration). The planar
transom faces are dropped: their boundary is a 1.6 mm polyline that does not
sew to the hull's spline edges, and the repair step rebuilds the transom as a
planar cap from the hull's own edge, which closes exactly. Faces are sewn
first so the mesher discretises shared edges once (conformal triangles).
Output is ASCII STL in millimetres, IGES frame (x forward, midship x = 0).
"""
import os

import MeshPart
import Part

IGES_DIR = os.environ.get("JBC_IGES_DIR", "/tmp/jbc1_dl/iges")
OUT = os.environ.get("JBC_OUT", "/tmp/jbc1_work/jbc_bare_mm.stl")
FILES = tuple(os.environ.get("JBC_FILES", "jbc.igs").split(","))
#: Planar faces dropped by their x position (mm): the transom, rebuilt as a cap,
#: and any internal partition faces named in JBC_DROP_X.
DROP_X_MM = [-3625.0] + [float(v) for v in os.environ.get("JBC_DROP_X", "").split(",") if v]
SEW_TOL_MM = float(os.environ.get("JBC_SEW_TOL", "0.2"))
LIN_DEFL_MM = float(os.environ.get("JBC_LIN_DEFL", "0.25"))
ANG_DEFL_RAD = float(os.environ.get("JBC_ANG_DEFL", "0.10"))

faces = []
for name in FILES:
    shape = Part.Shape()
    shape.read(os.path.join(IGES_DIR, name))
    faces += shape.Faces


def is_dropped(face):
    box = face.BoundBox
    return any(abs(box.XMin - x) < 0.05 and abs(box.XMax - x) < 0.05 for x in DROP_X_MM)


kept = [f for f in faces if not is_dropped(f)]
compound = Part.makeCompound(kept).copy()
compound.sewShape(SEW_TOL_MM)
mesh = MeshPart.meshFromShape(Shape=compound, LinearDeflection=LIN_DEFL_MM,
                              AngularDeflection=ANG_DEFL_RAD, Relative=False)
mesh.write(OUT)
print(f"faces {len(faces)} kept {len(kept)} facets {mesh.CountFacets} -> {OUT}")
