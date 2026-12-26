#!/usr/bin/env python3
"""Convert a formatted AFLR3 .ugrid (+ .mapbc) to a gmsh 2.2 ASCII .msh for gmshToFoam.

The NASA TMR hcf_wing generator writes one record per line: a header
(nnodes ntri nquad ntet npyr npri nhex), node coordinates, boundary
triangles, boundary quads, one boundary tag per face, then tets, pyramids,
prisms and hexes. Vertex order of prisms and hexes is the same as gmsh's
(bottom face then top face); orientation is checked afterwards by checkMesh.
AFLR3 pyramids require reordering for gmsh and are rejected. The grids
used here (igrid_type 5) are all hex.

Optionally scales coordinates (the generator uses root chord = 1).

Usage: ugrid2msh.py grid.ugrid grid.mapbc out.msh [scale]
"""
from __future__ import annotations

import math
import sys
from numbers import Real


def main(ugrid: str, mapbc: str, out: str, scale: float = 1.0) -> None:
    if isinstance(scale, bool) or not isinstance(scale, Real) or not 0 < scale <= sys.float_info.max:
        raise ValueError("scale must be positive and finite")
    names = {}
    with open(mapbc, encoding="utf-8") as fh:
        nb = int(fh.readline().split()[0])
        for _ in range(nb):
            parts = fh.readline().split()
            names[int(parts[0])] = parts[2]
    with open(ugrid, encoding="utf-8") as fh, open(out, "w", encoding="utf-8") as fo:
        nn, ntri, nquad, ntet, npyr, npri, nhex = map(int, fh.readline().split())
        if nn <= 0 or min(ntri, nquad, ntet, npyr, npri, nhex) < 0 or not (ntet or npyr or npri or nhex):
            raise ValueError("invalid grid counts")
        if npyr:
            raise ValueError("AFLR3 pyramids need reordering before conversion")
        fo.write("$MeshFormat\n2.2 0 8\n$EndMeshFormat\n")
        fo.write(f"$PhysicalNames\n{len(names) + 1}\n")
        for tag, name in sorted(names.items()):
            fo.write(f'2 {tag} "{name}"\n')
        vol_tag = max(names) + 1
        fo.write(f'3 {vol_tag} "internal"\n$EndPhysicalNames\n')
        fo.write(f"$Nodes\n{nn}\n")
        for i in range(1, nn + 1):
            x, y, z = (float(v) * scale for v in fh.readline().split())
            if not all(map(math.isfinite, (x, y, z))):
                raise ValueError(f"non-finite coordinates at node {i}")
            fo.write(f"{i} {x:.15g} {y:.15g} {z:.15g}\n")
        fo.write("$EndNodes\n")
        tris = [fh.readline().split() for _ in range(ntri)]
        quads = [fh.readline().split() for _ in range(nquad)]
        tags = [fh.readline().split()[0] for _ in range(ntri + nquad)]
        nel = ntri + nquad + ntet + npyr + npri + nhex
        fo.write(f"$Elements\n{nel}\n")
        k = 0
        for face, tag in zip(tris + quads, tags):
            k += 1
            etype = 2 if len(face) == 3 else 3
            fo.write(f"{k} {etype} 2 {tag} {tag} {' '.join(face)}\n")
        for count, etype, nv in ((ntet, 4, 4), (npri, 6, 6), (nhex, 5, 8)):
            for _ in range(count):
                k += 1
                verts = fh.readline().split()
                if len(verts) != nv:
                    raise SystemExit(f"element {k}: expected {nv} vertices, got {len(verts)}")
                fo.write(f"{k} {etype} 2 {vol_tag} {vol_tag} {' '.join(verts)}\n")
        fo.write("$EndElements\n")
    print(f"nodes {nn} tri {ntri} quad {nquad} tet {ntet} pyr {npyr} prism {npri} hex {nhex}")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2], sys.argv[3], float(sys.argv[4]) if len(sys.argv) > 4 else 1.0)
