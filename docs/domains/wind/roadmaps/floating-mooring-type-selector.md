# Floating wind mooring type selector by water depth

Status: **road map only, not built.** Added 15 Dec 2026 for part 3 of the
public offshore wind article series ("Floating wind mooring against water
depth"). The series plan lives in the website repository at
`docs/series/offshore-wind.md`.

## Notepad

**Design question.** For one floating wind turbine at a given water depth,
which mooring family is a sensible first pick: chain catenary, semi-taut or
taut synthetic, or tension leg (TLP) tendons? What line length, seabed
footprint, pretension and anchor load does each give, and which check rules
each one out?

**Starting point.** The pieces exist; the selector that ties them together
does not.

- Catenary geometry and tension:
  [`subsea/mooring_analysis/catenary.py`](../../../../src/digitalmodel/subsea/mooring_analysis/catenary.py)
  (touchdown catenary, inextensible) and
  [`floating_wind/fowt_static_checks.py`](../../../../src/digitalmodel/floating_wind/fowt_static_checks.py)
  (`solve_catenary`, elastic, two endpoints).
- Mooring family enum and the watch circle against the dynamic cable bend
  radius:
  [`orcaflex/mooring_design_fowt.py`](../../../../src/digitalmodel/orcaflex/mooring_design_fowt.py)
  (`MooringType`: catenary, taut, hybrid; `FloaterType`: spar, semi, TLP).
- Floater archetypes and screening:
  [`floating_wind/floaters.py`](../../../../src/digitalmodel/floating_wind/floaters.py),
  [`floating_wind/screening.py`](../../../../src/digitalmodel/floating_wind/screening.py)
  (`_mooring_check`).
- Anchor capacity:
  [`geotechnical/anchors.py`](../../../../src/digitalmodel/geotechnical/anchors.py)
  (`drag_anchor_capacity`, `suction_anchor_capacity`, `check_anchor_fos`).

**Gap.** No function takes water depth (and a few floater and soil inputs)
and returns the candidate mooring families with the reason each passes or
fails. Today the family is an input, never an output.

## Proposed tool

A small pure-Python screen, `floating_wind/mooring_selector.py`, with no
solver dependency.

| Item | Content |
| --- | --- |
| Inputs | Water depth (m); floater type; design horizontal load at the fairlead (kN); allowed offset (% of depth); allowed seabed footprint radius (m); soil class (clay or sand); line options (chain grade and size, polyester size, tendon size) from a YAML catalogue of public values. |
| Per family | Catenary chain: line length and footprint for the design load from the existing catenary solver; pretension; anchor horizontal load. Semi-taut and taut polyester: line length from the depth and a chosen angle at the seabed, stiffness from a published polyester stiffness range, offset at design load; anchor uplift. TLP: tendon tension needed for the design load and offset, set-down at the allowed offset. |
| Checks | Offset against the limit; footprint against the limit; line utilisation against a stated safety factor (input, with its standard and edition named); chain on the seabed at design load (catenary); anchor type able to take uplift (taut and TLP need vertical capacity); a call to the watch circle check where a dynamic cable is defined. |
| Output | One row per family: pass or fail per check, line length, footprint, pretension, anchor load, and the governing reason. A depth sweep (for example 50 m to 1,500 m) gives the chart for the article: which family survives at each depth. |
| Not in scope | Dynamics, fatigue, line dynamics, shared moorings, clump weights and buoys. Mark them **not evaluated**. |

Table 1. Scope of the proposed selector.

## Tests to write with it

- Catenary row reproduces the existing catenary solver for the same line and
  load (no second catenary implementation).
- A published floating wind reference mooring (for example the public
  IEA 15 MW semisubmersible reference design, already used in
  `floating_wind/iea15_*`) is classed as passing for catenary at its stated
  depth.
- Monotonic checks: footprint for catenary grows with depth; a taut family is
  flagged as needing an anchor with vertical capacity.
- Inputs outside range fail closed with a clear message.

## Next steps, in order

1. Write the line catalogue YAML from public sources, each value with its
   source and access date.
2. Build `mooring_selector.py` on the existing catenary and anchor
   functions; add the tests above.
3. Add the depth sweep and one chart for the article.
4. Consider a read-only MCP tool and a website calculator after the article,
   reusing the same engine (not a separate JavaScript copy; see the wall
   thickness road map for why).

## Related, lower priority

Part 1 of the series uses public capital cost splits for fixed-bottom farms.
[`floating_wind/economics.py`](../../../../src/digitalmodel/floating_wind/economics.py)
has `CapexBreakdown` for floating farms only (turbine, substructure, mooring,
array and export cable, installation, development). A fixed-bottom variant
(foundation and transition piece in place of substructure and mooring, plus
offshore substation and contingency lines) would let a later article compute
capex per MW instead of quoting it. Not needed before part 3.
