# Viscous roll damping: generic report and screening

Source of the generic roll damping report, I-0500-RD revision 5 (living report,
12 Nov 2026), and pointers to the screening driver that project notes use.

| File | Holds |
|---|---|
| `roll-damping-generic-review-r5.md` | Report text, revision 5, as issued; `{{FIG:name}}` places a figure |
| `build_report.py` | Report figures and the self-contained HTML page |
| `study.json` | Numbers behind the figures, from `examples/hydrodynamics/roll_damping/generic_roll_damping_study.py` |
| `fig-schematic.svg` | Barge and ship sections with the symbols used (Figure 4.1) |

Build the page (needs the `markdown` package):

```
python docs/domains/hydrodynamics/roll-damping/build_report.py --out roll-damping-generic-review-r5.html
```

Regenerate `study.json` (the knowledge-base root resolves the calculator citations
and holds the Q6 table of the four container-ship reproduction rows):

```
python examples/hydrodynamics/roll_damping/generic_roll_damping_study.py --out docs/domains/hydrodynamics/roll-damping/study.json --wiki-root <knowledge-base clone>
```

## Project use

A project keeps only its inputs and its note text. The calculation and the note
page come from this repository:

- `digitalmodel.hydrodynamics.roll_damping_screening`: input-file-driven screening
  of a barge hull (base case, amplitude sweep, sensitivity grid over KG, kxx,
  amplitude and A44 / I44, named cases, bilge keels, the rounded-bilge sectional
  formula, and the kxx, amplitude and B44 that a target roll period or damping
  implies).
- `digitalmodel.hydrodynamics.roll_damping_report`: chart helpers and the page
  builder; figures are defined in the input's `report` section from result paths.
- Example: `examples/hydrodynamics/roll_damping/generic_barge_screening.yml`,
  its note text and its results.

```
python -m digitalmodel.hydrodynamics.roll_damping_screening input.yml --out results.json --citation-root <knowledge-base clone> --note note.md --html note.html
```
