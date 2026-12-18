# Flexible risers

## Notepad

**Design question.** Where does bending approach the product's minimum
bend radius? Track armour stress, top tension, end fitting loads and
clearance. For a pliant wave, also track tether tension and slack.

**Starting point.** The [comparison](../../orcaflex/flexible-riser-comparison.md)
checks supplied extrema and mesh sensitivity. [Armour checks](../../../../src/digitalmodel/subsea/flexible_pipes/design_checks_17J.py)
cite API 17J, ISO 13628-2 and API 17B. The [bend stiffener screen](../../../../src/digitalmodel/subsea/flexible_pipes/bend_stiffener.py)
also cites API 17L1 and 17L2.

**Gap.** The [product catalogue](../../../../data/flexible_pipe/data.json)
has no product records. The comparison needs section properties, sourced
limits and solved shapes before it can locate the governing bend.

## Next three steps for a lazy wave

1. Add a generic section and bend limits to the [lazy wave case](../../orcaflex/library/templates/riser_lazy_wave/spec.yml).
2. Sweep buoyancy position and uplift. Check sag and hog radii at near, far and cross offsets.
3. Refine the mesh around each bend and publish the minimum radius and clearance by offset.

## Next three steps for a pliant wave

1. Define the attachment, anchor, length and stiffness in the [pliant wave case](../../orcaflex/library/templates/riser_pliant_wave/spec.yml).
2. Verify zero load when slack and check taut tether force against extension.
3. Repeat the offset sweep and compare tether peaks and local bend margins with the lazy wave.

[All riser road maps](README.md)
