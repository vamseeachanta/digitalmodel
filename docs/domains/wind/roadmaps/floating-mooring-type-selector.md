# Comparing floating wind mooring types by water depth

The existing solvers check a specified mooring system. They do not select
a mooring family. A comparison at a given depth also needs the floater
type, design load, soil conditions, allowable offset and available footprint.

## Existing checks

- For catenary geometry and tension, use
  [`subsea/mooring_analysis/catenary.py`](../../../../src/digitalmodel/subsea/mooring_analysis/catenary.py)
  (touchdown catenary, inextensible) and
  [`floating_wind/fowt_static_checks.py`](../../../../src/digitalmodel/floating_wind/fowt_static_checks.py)
  (`solve_catenary`, elastic, two endpoints).
- For the watch circle check against the dynamic cable bend radius, see
  [`orcaflex/mooring_design_fowt.py`](../../../../src/digitalmodel/orcaflex/mooring_design_fowt.py)
  where `MooringType` covers catenary, taut and hybrid systems. A tension
  leg platform (TLP) is a `FloaterType`.
- For floater properties and the steady offset check, see
  [`floating_wind/floaters.py`](../../../../src/digitalmodel/floating_wind/floaters.py) and
  [`floating_wind/screening.py`](../../../../src/digitalmodel/floating_wind/screening.py)
  (`_mooring_check`).
- For anchor capacity, see
  [`geotechnical/anchors.py`](../../../../src/digitalmodel/geotechnical/anchors.py)
  (`drag_anchor_capacity`, `suction_anchor_capacity`, `check_anchor_fos`).
  These check horizontal drag capacity and vertical suction capacity
  separately. Taut moorings pull at an angle, so a combined horizontal and
  vertical capacity check still has to be built.

## Scope of a static comparison

Compare configurations at the same water depth and horizontal design
load. Record line length, seabed footprint, pretension, anchor demand and
offset for each configuration. Identify which limit governs.

| Mooring system | Static checks |
| --- | --- |
| Catenary chain | Check touchdown, suspended length, horizontal anchor load and the available seabed footprint. |
| Semi-taut or taut polyester | Check line angle and stiffness, offset under load and the vertical and horizontal components of anchor load. |
| TLP tendons | Check tendon tension and platform set-down at the allowable offset, and compare uplift with anchor capacity. |

Table 1. Static checks by mooring system.

Where a dynamic cable is present, check the bend radius at the limiting
offset. This comparison excludes dynamic response, fatigue, shared
moorings, clump weights and buoys.
