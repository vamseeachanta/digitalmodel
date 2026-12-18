# Riser analysis road maps and notepads

Publish the [connected drilling analysis](drilling.md) first. Use one mud
weight and one operating top tension. Increase wave height and show which
limit closes the operating window. Save the full case matrix for stage 2.

## Notepads by riser type

| Riser | First question |
| --- | --- |
| [Steel catenary (SCR)](steel-catenary.md) | How far does touchdown move with offset? |
| [Steel lazy wave (SLWR)](steel-lazy-wave.md) | Which buoyancy layout preserves clearance? |
| [Top-tensioned production (TTR)](top-tensioned.md) | How much stroke remains through heave? |
| [Flexible, lazy wave and pliant wave](flexible.md) | Where does each shape approach its bend limit? |
| [Hybrid riser tower](hybrid-tower.md) | How do jumper loads change tower inclination? |
| [Single-line offset riser (SLOR)](single-line-offset.md) | What base load follows from jumper pull? |
| [Buoyancy-supported riser](buoyancy-supported.md) | How do the tethers share load? |
| [Completion and workover](completion-workover.md) | How does offset change stress-joint demand? |
| [Export](export.md) | Which pressure state governs along the line? |
| [Import](import.md) | Where is the least margin during drawdown? |
| [Vertical lift for deep-sea mining](mining-lift.md) | How does solids inventory change top tension and axial periods? |

## How to update a notepad

After each step, link the generic input, code revision, independent check
and result. Record what changed, which assumption still matters and the
next question. Keep missing results marked **not evaluated**.

Use the [riser database](../../../riser_database.md) for input provenance and
the [standards crosswalk](../../../../data/riser_database/standards_crosswalk.csv)
for identifiers. A citation records what the code references. Verify the
edition, limits and applicability before claiming compliance.

Start with the [capability inventory](../riser-capability-inventory.md).
Its worked-case count predates the [six steel examples](../worked-configurations/scr-slwr-worked-configurations.md).
Use the [analysis criteria](../../../standards/analysis-parametric-lookup-criteria.html)
when preparing a report.
