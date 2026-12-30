# 1. Summary

The CAD reader package is a geometry ingestion interface. Analysis is performed
to determine whether coordinates have an explicit unit basis; key results are
summarized below. Computer-aided design is abbreviated as CAD.

Draft for client review

- Geometry ingestion is available for downstream analysis.
  - Straight Drawing Exchange Format (DXF) primitives and mesh faces are returned
    as indexed geometry in metres.
- Source units are required before coordinates are accepted.
  - Missing units are supplied by the caller; contradictory declarations are refused.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| 0 | 2026-10-19 | Initial interface and synthetic examples establish explicit units. |
| 1 | 2026-10-25 | Disclose exact-coordinate STL deduplication and test shared connectivity in both encodings. |
| 2 | 2026-11-05 | Add a synthetic DXF batch pilot with JSON, SVG and per-input check records. |

# 2. Scope

Geometry is read from DXF modelspace, stereolithography (STL) meshes and Wavefront
object (OBJ) meshes. Drawing (DWG) input is accepted only through a configured
external converter producing DXF.

The optional `cad` extra supplies Open CASCADE (OCCT) for STEP (.step, .stp)
and IGES (.iges, .igs). The reader transfers shape roots, applies face
placements and winding and returns indexed surface triangles. Vertex indices
are local to each face before assembly. Closed solids and open surfaces share
this representation. Analytic curves, annotations, independent wires and
assembly metadata are outside the returned geometry.

# 3. Basis and criteria

Unit consistency is evaluated before geometry is returned. A known file
unit and a caller declaration are required to agree, because an override changes
physical dimensions without changing the stored coordinates.

The conversion is x_m = x_s × f, where x_s is a source coordinate, f is metres per
source unit and x_m is the coordinate in metres. The metre identity, SI milli and
centi prefixes, international inch and international foot definitions are used.
The supported source symbols are `m`, `mm`, `cm`, `in` and `ft`.

No size plausibility threshold, curve tolerance, surface closure criterion or
structural acceptance limit is assigned. Those checks are NOT_EVALUATED by this
package and require a separate analysis with stated inputs and criteria.

# 4. Geometry model

World coordinates are returned in the immutable `CadGeometry` record. Indices
in each `GeometryEntity` address `points`; vertex order and face winding are retained.

The entity kinds are point, line, polyline, triangle and polygon. Closed
polylines repeat their first index. DXF object-coordinate systems are transformed
to the world coordinate system before length conversion. DXF layer and handle
metadata are retained. Mesh appearance, normals, materials and groups are omitted.

The `UnitDecision` record identifies `source_units`, `metres_per_unit` and a
basis of `file`, `caller` or `file_and_caller`. Its scale is applied once; result
`units` is always `m`. Coincident vertices are permitted. The meshio STL decoder
deduplicates exact-coordinate corners into shared point indices before unit
conversion, so source corner numbering is not preserved. Face vertex order and
winding are retained. No tolerance-based welding, triangulation or healing is
performed on STL or OBJ input.

# 5. Supported formats

The supported geometry is bounded explicitly. An unsupported DXF modelspace
entity causes the complete read to fail; no partial drawing is returned.

- STEP and IGES: triangulated faces. IGES model scale must be one.
- DXF: POINT, LINE, straight LWPOLYLINE, straight two-dimensional or
  three-dimensional POLYLINE, and triangular or quadrilateral 3DFACE entities.
- DXF exclusions: bulge arcs, width, thickness, fitted polylines, polygon meshes,
  polyfaces, blocks, text, circles, splines and other unlisted modelspace entities.
  Paperspace is outside the read scope. Layout units are not modelspace units.
- STL: ASCII and binary triangle meshes, including binary headers starting with
  `solid`. Header text is not treated as a unit declaration.
- OBJ: polygon faces with positive or relative negative position indices. Inline
  comments are removed. Appearance indices are discarded. Line, point, freeform,
  continuation and other unlisted records are refused.
- DWG: converter call interface followed by the same DXF geometry and units rules.

# 6. Use

Optional dependencies are loaded only by their readers. The `drawings` extra
provides ezdxf for DXF; the `mesh` extra provides meshio for STL and OBJ. The
repository dependency constraint `numpy<2` also applies. Importing this package
requires neither reader dependency.

```python
from digitalmodel.cad import read_cad

# DXF units are read from the modelspace declaration.
drawing = read_cad("geometry.dxf")

# A mesh has no trusted length declaration in this interface.
mesh = read_cad("surface.stl", units="mm")
assert mesh.units == "m"
```

The DWG converter is supplied as an argument vector. The converter is required
to preserve coordinate values and their unit basis; unitless output is accepted
only with a caller declaration for those output coordinates. No shell expansion
or automatic executable discovery is performed.

```python
from pathlib import Path
from digitalmodel.cad import DwgConverter, read_cad

converter = DwgConverter(
    command=("dwg-to-dxf", "{input}", "{output}"),
    timeout_seconds=60,  # Caller-selected operational timeout, not a design limit.
    work_dir=Path("scratch"),  # An existing, writable directory.
)
geometry = read_cad("geometry.dwg", converter=converter)
```

A fresh subdirectory retains `converted.dxf` and `converter.log` for each attempt.
The converter runs in that subdirectory. Nonzero exit, timeout, missing output,
output symlinks and output directories are refused. The original input is passed
by absolute location; converter software is trusted to respect its input. The
package bundles no converter and has no DWG decoder.

# 7. Validation

Expected coordinates are established independently in synthetic test docstrings.
The metric prefix and customary-unit products are calculated by hand, and
position indices are checked against the fixture definitions.

Tests cover world-coordinate transforms, triangular and polygonal faces, missing
and conflicting units, non-finite coordinates, malformed inputs, optional
imports and explicit converter failures. Two-facet ASCII and binary STL fixtures
check that six corners with one repeated position produce five points and one
shared index while retaining face vertex order. Converter tests copy a synthetic DXF;
they establish call behavior, not DWG fidelity. No third-party drawing is used.

# 8. Failure handling

A failed ingestion is reported as `CadReadError`, with `UnitsError` identifying
unit failures. Missing optional packages raise an `ImportError` naming the extra.

An absent unit declaration is resolved by obtaining the coordinate unit from an
authoritative drawing basis and supplying it explicitly. A contradictory or
unsupported declaration is resolved in the source export. Unsupported geometry
is exported to a supported representation with a documented conversion basis.
Converter failures are investigated using retained diagnostics. Output from a
successful converter is still subject to independent fidelity review.

# 9. Appendix

The data basis and source locators are recorded here. No real drawing or inferred
physical dimension is included.

## 9.1 Data register and quality evidence

All fixtures are synthetic and are created in temporary directories by tests.
No missing dimension is filled by assumption. Geometry quality, geometric
fidelity, design suitability and source authenticity are NOT_EVALUATED.

The pre-flight checklist covers explicit unit basis, independent expected
coordinates, refusal of unsupported geometry, optional dependencies, retained
converter evidence and documented kernel limitations. The synthetic triangle
schematic and comment controls are included in the accompanying HTML guide.

## 9.2 Sources and companion artifacts

- NIST SP 811 (2008), Appendix B.8, foot and inch entries:
  [conversion factors](https://www.nist.gov/pml/special-publication-811/nist-guide-si-appendix-b-conversion-factors/nist-guide-si-appendix-b8).
- NIST SI Prefixes, table updated 2025-08-13, milli and centi rows:
  [prefix definitions](https://www.nist.gov/pml/owm/metric-si-prefixes).
- ezdxf 1.4.5, DXF Units, `$INSUNITS` table:
  [DXF units](https://ezdxf.readthedocs.io/en/stable/concepts/units.html).
- ezdxf 1.4.5, LWPOLYLINE, world-coordinate vertices and bulge semantics:
  [lightweight polyline](https://ezdxf.readthedocs.io/en/stable/dxfentities/lwpolyline.html).
- Library of Congress, OBJ format description, updated 2025-02-18,
  Description and Notes, Potential interoperability issues:
  [OBJ format](https://www.loc.gov/preservation/digital/formats/fdd/fdd000507.shtml).
- meshio 5.3.5, reader interface and published STL/OBJ reader implementations:
  [published distribution](https://pypi.org/project/meshio/5.3.5/).
- [Commentable HTML guide](../../../docs/cad-reader/guide.html) and
  [change panel data](../../../docs/cad-reader/changes.json).
- Synthetic validation in `tests/cad/` and `tests/integration/test_cad_exchange.py`.

# 10. Further development

STEP uses [OCCT STEPControl_Reader](https://dev.opencascade.org/doc/refman/html/class_s_t_e_p_control___reader.html)
FileUnits and a millimetre transfer unit. Mixed length contexts are refused.
The [IGES global section](https://dev.opencascade.org/doc/refman/html/class_i_g_e_s_data___global_section.html)
provides the flag and unit name (IGES 5.3, parameters 14 and 15).
A caller must supply missing units even when the kernel has a default.
For example, `read_cad("part.step")` reads declared units and
`read_cad("surface.igs", units="mm")` checks or supplies millimetres.

The tessellation uses the installed OCCT `IMeshTools_Parameters` defaults.
The tests use a closed box of volume 6 m³ and a translated open rectangle
in inch and millimetre exports. Transfer failure or an unmeshed face stops
the read. Curved-face accuracy and mesh convergence are not established.

Curved DXF entities, block expansion, assembly metadata and converter fidelity
checks remain separate extensions. Analysis-specific geometric criteria are
provided by downstream consumers.


# 11. DXF batch pilot

The first bounded slice of issue #3297 exports the reader's supported DXF
primitives to normalized JSON and an XY SVG preview. It uses ezdxf's headless
SVG backend, defusedxml for XML validation, and the already declared Pillow dependency. ezdxf is MIT licensed;
no GUI or non-commercial-only converter is required by this slice.

Run from a source checkout with the `drawings` extra and core dependencies
available. Supply an output directory that does not exist:

```sh
PYTHONPATH=src python -m digitalmodel.cad.pilot \
  --output "$TMPDIR/dxf-exports" drawings/*.dxf
```

`--units mm` supplies a missing source unit declaration; it does not override a
contradictory one. The existing reader's unsupported-entity and unit gates apply
to the complete input. Curves, text and blocks remain unsupported.

Each requested input gets an ordinal record in `report.json`. Input capture,
geometry and units, JSON export, SVG export and artifact validation each have a
`pass`, `fail` or `not_run` result. SHA-256 identifies a retained `source.dxf`
snapshot, and geometry is read from those exact captured bytes. Numbered
subdirectories keep duplicate source basenames separate. Input locations and raw
exception text are omitted from the report. Per-file errors use a stage code;
an unavailable dependency names the `drawings` extra. Partial artifacts remain
available locally for diagnosis, but only fully validated exports are listed in
`outputs` and counted as successful. Inputs and existing destinations are never
replaced.

The report records Python and ezdxf versions, counts, percentage and elapsed
seconds. At least 90% of requested inputs must pass every check for CLI exit 0;
a lower rate returns 1, and a setup error returns 2. The threshold is evaluated
before rounding the displayed percentage. Empty batches are refused.

JSON retains metre coordinates, indices, source layer and handle metadata, and
unit provenance. SVG contains accepted geometry fitted to a square preview page;
source styling and source layer visibility are omitted. Point markers are
presentation symbols. SVG is an XY projection, without a physical drawing scale:
Z coordinates can collapse in the preview and no 3D fidelity is established.
The artifact check refuses XML entity declarations and requires graphical elements; it is not a
geometric comparison or a suitability assessment.

Synthetic inputs are generated by `tests/cad/test_pilot.py`; nothing is fetched
from a drawing collection. A focused run rebuilds fixtures and exports in a
caller-selected temporary directory:

```sh
PYTHONPATH=src uv run --no-project --with pytest --with pytest-asyncio \
  --with 'ezdxf>=1.3,<2' --with 'defusedxml>=0.7.1,<1' \
  --with 'numpy<2' --with 'pillow==10.1.0' \
  python -m pytest tests/cad/test_pilot.py -q -rA -p no:cacheprovider \
  --basetemp="$TMPDIR/dxf-pilot-tests"
```

The ten-file synthetic cases check 100.0%, 90.0% and 80.0% conversion outcomes.
Other tests exercise units, malformed or missing inputs, export failures,
duplicate basenames, small and axis-aligned geometry, and destination retention.
These results do not establish the conversion rate or runtime for legacy files.

`digitalmodel.cad.export` writes the triangle and polygon faces of a
`CadGeometry` as binary STL (metres, no units in the file) and as glTF 2.0
(metres, CAD Z-up mapped to glTF Y-up by (x, y, z) -> (x, z, -y)), without
extra dependencies. Polygons are fan-triangulated from their first vertex;
concave, self-intersecting and non-planar polygons refuse the export, as does a
face with zero area in the float32 coordinates written. Triangle areas,
windings and polygon turns are computed in exact rational arithmetic, so
binary64 cancellation cannot turn a collinear face into a surface, and any
reflex vertex, however shallow, refuses the export in the input or as stored.
Straight vertices are allowed wherever the fan starts. If a fan triangle is
a segment in the input, the exporter omits it only if it remains a segment
after float32 rounding. Otherwise the export fails. Every fan triangle must
face the polygon's normal, so a crossing polygon whose turns look nearly
straight is refused too. One exact Newell normal serves the planarity, turn
and fan tests, so translating a flat face (for example to X = 1e6 m) does not
make it non-planar. Integer coordinates (NumPy int32 included) are taken
whole, Fraction and Decimal values exactly and float32 exactly, and the glTF
axis map negates the float values (a NumPy uint8 or int32 cannot wrap); a
missing, boolean, non-numeric or non-finite coordinate
refuses the export. The exports are not yet
part of the DXF pilot report.

`digitalmodel.cad.step_check.check_step` reads one STEP file with the
OpenCASCADE kernel of the `cad` extra (cadquery-ocp, imported as `OCP`) and
returns B-rep validity, solid count, the bounding box in metres, the volume in
cubic metres summed over the solids, and the count of faces that belong to no
solid (`free_face_count`; such faces stay out of the volume). The file's own
length unit sets the scale; a file without a solid, malformed text and
non-finite results are refused. Validity is topological only; fidelity is
NOT_EVALUATED. Synthetic box, cylinder, two-solid and box-plus-free-face STEP
files in `tests/cad/test_step_check.py` check the values against closed-form
volumes and extents.

`digitalmodel.cad.step_mesh.tessellate_step` meshes the faces of the same
STEP solids with OpenCASCADE `BRepMesh` and returns the triangles as a
`CadGeometry` in metres, which `write_stl` and `write_gltf` export. The caller
sets the chord deflection in metres, at least 1e-7, and the angular deflection
in radians, [1e-12, pi]; smaller values are refused because the kernel
rejects them (Precision::Confusion and Precision::Angular). Only faces that
bound a solid are meshed, so a free face or open shell in the same file is left
out. Triangles on reversed faces are flipped so every normal points out of
the solid. Facets are chords of curved faces: a synthetic cylinder's faceted
volume lies within 1% below the closed form, and a drilled box checks the hole
wall's outward winding. Watertightness and fidelity are NOT_EVALUATED.

`digitalmodel.cad.step_volume.mesh_step_tetra` passes those outward
triangles to gmsh (the `cfd` extra, GPL, free for commercial use) as one
discrete surface, merges coincident nodes and fills the enclosed volume with
linear tetrahedra, without the gmsh OpenCASCADE kernel. Zero-area triangles
that the tessellation leaves at a pole or apex (sphere, cone, domed head) are
dropped first. The tetrahedra must all have positive volume and sum to the
facet volume within 1e-9 (relative). All solids share one surface loop, so a
closed internal cavity or a nested solid fails that check and is refused, and
separate solids touching on an edge share its merged nodes.
`write_c3d4_inp` writes the nodes and `*ELEMENT, TYPE=C3D4` cards only;
material, section, boundary and step cards belong to the analysis deck. A
synthetic box fills to 10 x 20 x 30 mm3 = 6.0e-6 m3, and, where `ccx` is
installed, a CalculiX static run of it returns base reactions equal to the
1000 N applied to the free top nodes. Mesh quality is NOT_EVALUATED.

The DXF pilot also takes `.step` and `.stp` inputs in the same batch, so
one report gives a mixed-format success rate. A STEP row (`"format": "step"`)
has the checks input, step_check, stl, gltf and artifacts; `check_step`'s
validity, solid count, bounding box and volume are logged under `"step"`, and
a solid that is not valid or has no positive volume fails step_check. The
artifact check compares the STL size (84 + 50 bytes per facet) and the glTF
index count with the facet count. `--step-deflection` (metres, > 0) sets the
tessellation chord deflection and is required when a STEP input is given;
`report.json` is schema version 2. A synthetic 8 DXF + 1 box + 1 malformed
STEP batch passes 9 of 10 (90.0%).

`.dwg` inputs join the same batch through a `DwgConverter` (`dwg_converter=`
in the API, or `--dwg-command` with `--dwg-timeout` seconds on the command
line). The command line is split by `shlex` but never run by a shell, and
needs both `{input}` and `{output}`. On Linux and macOS shell quoting rules
apply, so a backslash escapes the next character. On Windows backslashes are
kept and one pair of surrounding double or single quotes is removed from each
argument, so `C:\tools\dwg2dxf.exe {input} {output}` works unquoted and a path
with spaces is quoted. Quotes inside an argument are kept as literal
characters, so `--out="{output}"` is passed with its quotes; write such an
argument without quotes. The timeout is in seconds, > 0 and at most
`threading.TIMEOUT_MAX`, the lock-wait limit, used as a safe bound for the
subprocess wait. `--output` is made absolute with `os.path.abspath`: a
relative path is taken from the current directory and `..` is removed as
text, so `--output ../exports` works. A DWG row
(`"format": "dwg"`) has the checks input, dwg_to_dxf, geometry_and_units,
json, svg and artifacts; it counts only when all six pass. The converter reads
the retained `source.dwg` snapshot and writes its `converted.dxf` and
`converter.log` in a fresh `cad-converter-*` subfolder of that input's numbered
directory; `outputs` lists that DXF path with the JSON and SVG. A nonzero
exit, a timeout or a missing DXF fails dwg_to_dxf. The report's toolchain
records the converter's executable name only. Tests use a synthetic
copy-a-DXF converter, so they establish the call path, not DWG fidelity.

The remaining issue scope is open: a run with a real DWG decoder such as
LibreDWG (its `dwg2dxf` options are not confirmed here) and a one-minute
complete rebuild.

The SVG API basis is the ezdxf drawing add-on documentation,
[SVGBackend usage](https://ezdxf.readthedocs.io/en/stable/addons/drawing.html#svgbackend).
