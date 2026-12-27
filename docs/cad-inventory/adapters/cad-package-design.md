# `digitalmodel.cad` package design (issue #1016)

**Recommendation.** The licence-free CAD adapter package is kept as the existing
flat `digitalmodel.cad` modules, grouped by role in this document instead of
being moved into `neutral/`, `drawings/`, `convert/` and `validate/`
subpackages. A move would break the import paths used by the tests, the DXF
pilot and examples while adding no capability. Subpackages are recommended
only when one role grows beyond a few modules. The first missing role,
round-trip validation, is scaffolded here as `cad/roundtrip.py`.

Inputs: [cad-portability-plan.md](../cad-portability-plan.md) (PR #1010),
adapter epic #1011, issues #1004 and #1012 to #1015.

## 1. Roles and modules

| Role (plan name) | Module on main | State |
|---|---|---|
| neutral: STEP read, validity, extent, volume | `step_check.py` (`check_step`, `read_solid_shape`) | done, OpenCASCADE via the `cad` extra (`cadquery-ocp`) |
| neutral: STEP tessellation and tetra mesh | `step_mesh.py`, `step_volume.py` | done |
| neutral: IGES surfaces, Parasolid | none | deferred; no open-source Parasolid reader exists (see `seat-export/README.md`) |
| drawings: DXF read | `dxf.py`, `reader.py` (`read_cad`) | done, `ezdxf` |
| drawings: DWG to DXF | `converter.py` (`DwgConverter`, `read_dwg`) | done, external converter configured by the caller |
| mesh read: STL, OBJ | `mesh.py` | done, `meshio` |
| convert: STL, glTF 2.0 | `export.py` | done, dependency-free |
| convert: 3MF, STEP AP242 write | none | follow-up |
| convert: SolidWorks/Inventor to STEP (seat-gated) | `docs/cad-inventory/adapters/seat-export/*.bas` | done as macros; runs only on a licensed seat, outside the package |
| validate: round-trip invariants | `roundtrip.py` (`compare_step_checks`) | scaffolded by this change |
| shared: units and records | `units.py`, `models.py` | done |
| batch pilot | `pilot.py` | done (synthetic DXF batch) |

Table 1. Roles of the plan mapped to modules on main.

## 2. Rules every adapter follows

- Lengths are returned in metres. A file without a declared unit needs the caller's unit;
  a contradiction between the two is refused (`units.py`).
- Optional kernels are imported lazily. A missing one raises `ImportError` naming the extra.
- Inputs are refused when non-finite or of the wrong type: booleans, None, NaN,
  complex and text. New modules check them with `digitalmodel.common.validate`.
  `models.normalized_geometry`, through which the DXF, mesh, exchange and STEP mesh
  readers pass their coordinates, checks each coordinate with `validate.finite` and
  raises `CadReadError`; `export._exact` keeps its own check.
- Topological validity, geometric fidelity and physical validation are reported
  separately (`.claude/rules/geometry-validation.md`). A valid B-rep proves topology only.

## 3. Round-trip validation (`roundtrip.py`)

`compare_step_checks(source, portable)` compares two `StepCheck` records from
`check_step`, one for the source and one for its converted copy:

| Invariant | Default limit | Basis |
|---|---|---|
| B-rep valid, both files | required | `BRepCheck_Analyzer` |
| Solid count | exact | plan section 4 |
| Volume | relative difference at most 1e-3 (0.1 %) | plan section 4 (project choice) |
| Each bounding-box extent | absolute difference at most 1e-4 m (0.1 mm) | plan section 4 (project choice) |

Table 2. Round-trip invariants and their default limits.

These limits are the plan's suggested values, not taken from a standard. Volume
stands in for mass at a single density. Extents are compared, not corner positions,
so a translated copy passes. Differences are formed in exact rational arithmetic.
A pass is a screen: shape identity is not established by four invariants, and
the plan's vision and adversarial layers stay separate steps.

## 4. Follow-up work (not in this change)

1. Assembly component count and logged face count in `StepCheck`, exact compare.
2. STEP AP242 writer and 3MF emitter under the convert role.
3. IGES surface reader on the same OpenCASCADE kernel.
4. A per-asset JSON sidecar recording source, master, derivatives and the round-trip result.
