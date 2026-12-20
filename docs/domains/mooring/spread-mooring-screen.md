# Spread-mooring screen: offset and tension, intact and one line lost

`digitalmodel.marine_ops.marine_engineering.mooring_analysis.spread_mooring_screen.screen`
(PRO-134, #5463). It is a feasibility screen for a floating platform on a spread
mooring, written so that an MCP tool can call it with one mapping of inputs.

## Inputs

| Key | Content | Unit |
|---|---|---|
| `water_depth` | Depth at the anchors; the seabed is flat | m |
| `lines[].fairlead` | Fairlead `[x, y, z]` in the platform frame, `z` negative below the surface | m |
| `lines[].segments` | From the anchor: `name`, `length`, `weight_per_length` (submerged), `ea`, `mbl` | m, N/m, N, N |
| `lines[].pretension` | Fairlead tension at zero offset; sets the anchor position | N |
| `lines[].azimuth_deg` | Direction from fairlead to anchor; default: from the centre through the fairlead | deg |
| `load` | `magnitude` and `heading_deg` (direction the load pushes) | N, deg |
| `hull_points` | Optional `name` and `point` `[x, y, z]` for clearance | m |

Table 1. Inputs of `screen`. A missing input is refused by name.

## Method

Each line is the elastic multi-segment catenary in
`marine_ops/marine_analysis/catenary/multi_segment.py`. H is constant along the
line and the vertical force rises by each segment's weight. Each segment follows
Jonkman, NREL/TP-500-41958 (2007), Eqs. 2-38. Where the vertical force walked
down from the fairlead reaches zero, the rest of the line lies on a frictionless
bed at tension H. With one segment the equations are those of `CatenarySolver`.
The tests check agreement to a relative 1e-8 at 100 m and 1,000 m depth.

The platform offset in surge and sway is solved from the load plus the fairlead
horizontal tensions. The 2x2 stiffness is the central difference of the line
force. The intact case and each single-line-removed case are solved. The worst
line to lose is the case with the smallest safety factor, found from all cases.

The signed clearance is the hull point elevation minus the line elevation at the
point's horizontal station in the line's vertical plane. A negative value means
contact. It is not evaluated outside the line's span or for a slack line.

## Limits

- Quasi-static offset only. The transient overshoot after a line breaks is not
  included and needs a time-domain analysis.
- Surge and sway only; no yaw, heave, pitch or roll.
- No current, wave or dynamic load on the lines.
- Flat frictionless seabed at the anchor elevation. Every segment must sink.
- A line shorter than its zero-tension span is reported as slack, with no
  horizontal force.

The example `examples/domains/mooring/spread_mooring_line_loss.py` uses invented
inputs only.
