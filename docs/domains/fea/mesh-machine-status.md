# Mesh machine implementation audit

Baseline: `6fdf789ee` (the available `origin/main`), 21 December 2026.
Statuses describe section 3 of `mesh-machine-plan.md` before this change.
DONE means the bounded implementation and offline oracle exist; it does not
establish code compliance. Native gaps are identified separately.

| Step | Status | Evidence file and remaining work |
|---|---|---|
| 1 | DONE | `src/digitalmodel/fea/mesh_machine/schema.py`; `tests/structural/mesh_machine/test_schema.py` pins units, resultant and missing basis. |
| 2 | DONE | `src/digitalmodel/fea/mesh_machine/convergence.py`; `tests/solvers/fea/test_mesh_convergence.py` pins the four-level sequence and invalid outcomes. |
| 3 | PARTLY | `src/digitalmodel/solvers/calculix/result_parser.py`; `tests/solvers/calculix/test_dat_stresses.py` pins tensors and STA matching, but explicit DAT step/increment labels are ignored. |
| 4 | DONE | `src/digitalmodel/fea/mesh_machine/interpret.py`, `paths.py`; `tests/solvers/fea/test_straight_scl.py` pins force, moment, rotation, coverage and review state. |
| 5 | PARTLY | `src/digitalmodel/fea/mesh_machine/plate_benchmark.py`; `tests/structural/mesh_machine/test_supported_square.py` pins mechanics and deck. Native ladder acceptance requires an executable. |
| 6 | PARTLY | `src/digitalmodel/fea/mesh_machine/plate_comparison.py`; `tests/structural/mesh_machine/test_supported_square.py` pins clamp signs and report. Native acceptance remains to verify here. |
| 7 | PARTLY | `src/digitalmodel/fea/mesh_machine/beam_strip.py`; `tests/structural/mesh_machine/test_beam_strip.py` pins independent bays; `tests/solvers/calculix/test_strip_native.py` requires ccx. |
| 8 | PARTLY | `src/digitalmodel/fea/mesh_machine/nozzle_study.py`, `components/plate_with_hole.py`; `tests/solvers/fea/test_nozzle_study.py` requires native remote agreement and converged SCLs. Hole domain qualification remains open. |
| 9 | PARTLY | `src/digitalmodel/fea/mesh_machine/tension_patch.py`; `tests/solvers/fea/test_tension_patch.py` pins affine mapping; native moved-cut validation requires ccx. |
| 10 | PARTLY | `catalog.py` (`PUBLIC_DIMENSIONS`), `nozzle_curves.py`; `tests/structural/mesh_machine/test_nozzle_curves.py`. Native curves for NPS 4 and 6, Sch 40 and 80, over 0.5 to 2.0 MPa ([nozzle-curves.md](nozzle-curves.md)). NPS 2 fails the junction SCL mesh screen. External loads, classification and code limits are not established. |

Table 1. Source audit; no owner decisions M01-M09 are assumed approved.

The first incomplete increment is step 3. Extend the existing parser to check
explicit DAT frame labels against the unique converged STA record. Retain the
headerless pinned stress family and the separate FRD display fields. The hand
oracles remain uniaxial (100,0,0,0,0,0) MPa giving von Mises 100 MPa and
hydrostatic (100,100,100,0,0,0) MPa giving zero. No recovery routine is added.

## Implemented change and validation

Step 3 now checks the explicit DAT identity against STA. A new step resets the
increment, incomplete labels fail, and earlier frames do not overwrite the
current identity. Headerless records retain the existing unique-time check.

Tests were written before the parser change: six new rejection cases failed
while 29 tests passed. After the fix, the following serial invocation produced
189 passed and 5 skipped, using the supplied Python environment:

```text
python -m pytest -o addopts= -p no:cacheprovider --import-mode=importlib tests/solvers/calculix/test_dat_stresses.py tests/solvers/calculix/test_missing_result_fields.py tests/solvers/calculix/test_stress_linearization.py tests/solvers/fea tests/structural/mesh_machine --basetemp=<fresh-writable-directory> --tb=short -q -rs
```

The default pytest temporary directory was inaccessible. A fresh writable
base directory resolved the setup error without changing tests. The five skips
are nozzle topology, native nozzle, native tension transfer, and the supported
and clamped native plate cases. Gmsh and ccx are unavailable on PATH. Native
validation of the changed parser is not established; synthetic fixtures do not
substitute for solver evidence. Step 3's identified code gap is closed, but its
native validation gap remains.

`git diff --check` passed. The full PR gate remains for the eventual PR head:
its repository-wide contracts scan the whole tree, which is outside this task's
restricted read scope. No new code limits, MCP exposure, solver installation or
owner decisions are introduced.
