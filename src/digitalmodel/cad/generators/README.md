# CAD part-family generators

`digitalmodel.cad.generators` builds solids for common mechanical part families with
build123d (OpenCascade). It is the reusable half of the CAD code library. Each part
converted from the drawing estate either matches a family here, with its measured
parameters, or keeps its own rule-based script, which is stored privately.

```python
from build123d import export_step
from digitalmodel.cad.generators import generate, expected_volume

flange = generate("plate_flange", od=200, bore=100, thickness=20, bolt_circle=160, n_bolts=8, bolt_hole_d=18)
export_step(flange, "flange.step")
expected_volume("plate_flange", od=200, bore=100, thickness=20, bolt_circle=160, n_bolts=8, bolt_hole_d=18)
```

build123d is optional. It is imported only when a part is built. `expected_volume` and the
standard tables work without it.

## Families

| family | parameters | frame |
|---|---|---|
| `weld_neck_flange` | od, thickness, hub_base_d, hub_weld_d, length_thru_hub, bolt_circle, n_bolts, bolt_hole_d, bore, raised_face_d, raised_face_h | face on z = 0, hub to +z |
| `plate_flange` | od, bore (0 = blind), thickness, bolt_circle, n_bolts, bolt_hole_d | base on z = 0 |
| `hex_nut` | across_flats, thickness, thread_d, chamfer_d and chamfer_angle (corner chamfer, both faces), csk_d and csk_angle (bore countersink, both faces) | base on z = 0 |
| `hex_bolt` | d, length, head_across_flats, head_height, chamfer_d and chamfer_angle (head top), tip_chamfer (45 deg) | head on z in [0, head_height], shank to -z |
| `stud_bolt` | d, length, chamfer (45 deg, both ends) | base on z = 0 |
| `washer` | inner_d, outer_d, thickness | base on z = 0 |
| `pin` | d, length, chamfer, head_d, head_h | base on z = 0 |
| `stepped_hub` | sections [(diameter, length), ...], bore | base on z = 0 |
| `padeye` | base_width, hole_height, thickness, hole_d, cheek_d, cheek_t | base on y = 0, plate centred on z = 0 |
| `clamp_segment` | inner_d, outer_d, length, lug_width, lug_thickness, bolt_hole_d, n_bolts_per_lug | split on y = 0, body on y >= 0 |
| `pipe_run` | od, points, bore, bend_radii | centreline through `points`; a bend radius per corner, 0 = mitre; ends cut square |
| `l_bracket` | length, width, thickness, flange_height, flange_thickness, fillet_r (root fillet, 0 = sharp) | flange back face on x = -flange_thickness, arm along +x on z in [0, thickness], width along +y |

Bolt holes on a circle straddle the +X axis: the first hole is at 180/n degrees.

## Design sweep (L bracket)

`digitalmodel.cad.bracket_sweep` and `scripts/cad/bracket_sweep.py` mesh each row of a
parameter table with gmsh (quadratic tetrahedra), solve it with CalculiX `ccx`, and write a
ranked table as CSV and HTML (#5906). The ranked table gives mass, peak von Mises stress,
maximum deflection, utilisation against the stated allowable, and wall time. One concept is
checked against the closed-form cantilever stress, with a two-mesh convergence check. The
30-concept table and its committed results are in `examples/cad/bracket_sweep/`.
`l_bracket_profile` gives the outline that the build123d solid and the gmsh mesher share.

```bash
python scripts/cad/bracket_sweep.py --table examples/cad/bracket_sweep/concepts_30.csv \
    --out examples/cad/bracket_sweep/results --jobs 8
```

## Standard sizes

`standards.py` holds ASME B16.5 Class 150 and 300 weld neck flange rows (NPS 1/2 to 24)
and ASME B18.2.2 heavy hex nut rows (1/2 to 4 in). Each table cites the public page its
values were copied from. The B16.5 tables do not give the bore, which depends on the
pipe schedule, or the raised-face diameter. The nut table does not give the chamfer
diameter. These are inputs.

```python
from digitalmodel.cad.generators.families import asme_b16_5_weld_neck, asme_heavy_hex_nut

f = asme_b16_5_weld_neck("4", 150, bore=102.3)   # mm by default
n = asme_heavy_hex_nut("1", chamfer_d=39.0)
```

No table is provided for hex bolts (ASME B18.2.1), washers (ASME B18.22.1) or padeyes.
For these families, take the dimensions from the governing standard or from a design
calculation, and pass them in.

## Simplifications

- Threads are not modelled. A nut bore and a bolt shank use the nominal diameter.
- Weld neck hubs are straight cones, with no weld bevel and no face serration.
- Corner chamfers have no closed-form volume. `expected_volume` integrates the area of the
  hexagon and disc intersection over the chamfer height (Simpson's rule, 2,000 intervals).
- Not modelled: washer faces under bolt heads and nuts, and nuts chamfered on one face only.
- Padeye proportions follow common practice. They are geometry only and are not a
  strength design.

## Tests

`tests/cad/test_generators.py` checks each closed-form volume against a hand value
written out in the test, and checks the cited table rows. When build123d is installed,
it also regenerates every family and compares the solid's volume with the hand value
(relative tolerance 1e-6).
