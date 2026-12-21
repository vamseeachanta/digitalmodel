# Worked calculations for the ansys package

Three small examples that use `digitalmodel.ansys` to produce hand-formula
results and APDL decks. They answer issue 1727. **No solver is run and no FEA
result exists in these folders.** All inputs are synthetic and illustrative.

| Folder | What it shows |
|---|---|
| `pressure_vessel_design/` | shell, head, MAWP, nozzle area check, hydrotest, two APDL decks |
| `multi_load_case/` | four load cases from YAML, one deck each, closed-form stress table |
| `thickness_sweep/` | MAWP against wall thickness, 20 to 80 mm, CSV and one deck per thickness |

Run any of them (default output is the `output/` folder next to the script):

    uv run python examples/ansys/worked-calculations/<folder>/run.py [--out DIR]

Output is deterministic and committed. `tests/ansys/test_worked_calculations.py`
re-runs each script and compares byte for byte, and checks key numbers against
hand arithmetic.

## What is not covered

- The allowable stress (138 MPa), yield (260 MPa), joint efficiency (1.0) and
  corrosion allowance (3 mm) are assumed inputs. They are not code values for
  any material. Take them from the governing code edition for a real design.
- The package formulae are the public thin-cylinder, ellipsoidal-head and
  simplified area-replacement forms. Full code rules (external pressure,
  head knuckle, nozzle limits, strength reduction factors, loads) are not applied.
- The APDL decks are axisymmetric wall slices with linear elastic material: a
  screening idealisation with no heads or nozzles.
- No flange example is included. The package can write flange geometry as APDL
  (`bolt_analysis.py`) but has no flange hand calculation to work through.
