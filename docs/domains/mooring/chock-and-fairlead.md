# Where a mooring line leaves the ship

`digitalmodel.subsea.mooring_analysis.chock_schematic` draws a generic elevation of the two common
leads for a berth mooring line and states how its vertical angle is measured.

![Closed chock and roller fairlead](chock-fairlead-schematic.svg)

Figure 1. Generic example: 8.0 m freeboard, shore fitting 2.0 m above the water, 18.0 m plan length. Not to scale.

## The angle rule

The vertical angle is measured at the point where the line leaves the ship: the centre of a closed
chock opening, or the top of the outboard roller of a fairlead. From there it is

`angle = atan(drop / horizontal length)`

where the drop is the height of that point above the shore fitting (dolphin hook or barge bitt) and the
horizontal length is the plan length of the line to it. Where the line lies on the ship's side before it
leaves, the length along the hull is added to the plan length: a line lying on a vertical side keeps one
slope, so it does not change the angle at the shore end.

For the example: drop = 8.0 + 0.7 - 2.0 = 6.7 m, so angle = atan(6.7 / 18.0) = 20.4 degrees. OCIMF MEG4
(2018) uses 25 degrees as the guideline for the vertical angle of a mooring line.

## Heights used

| Item | Default | Basis |
|---|---|---|
| Bulwark or rail above the deck | at least 1.0 m | International Convention on Load Lines 1966, Annex I, Regulation 25(2) |
| Closed chock opening centre above the deck | 0.7 m | Typical value, not from a standard |
| Roller fairlead roller top above the deck | 0.4 m | Typical value, not from a standard |
| Bitt post height | 0.7 m | Typical value, not from a standard |

Table 1. Default heights. Each one is an input; a project takes the ship's general arrangement and
fittings drawing.

```python
from digitalmodel.subsea.mooring_analysis.chock_schematic import LeadGeometry, chock_schematic_svg

svg = chock_schematic_svg(LeadGeometry(freeboard_m=8.0, lead_above_deck_m=0.7,
                                       shore_above_water_m=2.0, horizontal_m=18.0))
```

## Does the line touch the ship's side

`digitalmodel.subsea.mooring_analysis.hull_contact.line_hull_contact` takes a closed plan outline of the hull (waterline or deck edge, any polygon, a curved bow sampled finely), a chock, a far point and the direction the chock faces. It returns the length of line inside the outline, the exit point, the smallest clearance of the rest of the line to the hull (ignoring the edges the line touches at the chock and at each entry and exit), and a contact flag. Where the line touches, a fairlead or chafe protection is needed there.

Two lead angles are returned and must not be mixed: `lead_from_chock_deg`, from the chock axis to the line, and `lead_from_exit_deg`, from the outward hull normal at the exit point to the line. The OCIMF MEG4 (2018), section 3 clause for lead angles is not confirmed from the book, so no limit is checked.
