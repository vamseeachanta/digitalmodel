# A01 catenary riser hand check

The public A01 catenary riser, solved as an inextensible catenary on a flat
rigid seabed, has a top effective tension of 130.238 kN and touches down
99.500 m along the line from End A. These are open-source reference values for
[#3957](https://github.com/vamseeachanta/digitalmodel/issues/3957). Agreement
with OrcaFlex statics of the same model is not established; the solver
readback is the second, licensed part of that issue.

```text
Submerged weight (N/m) = 1305.259
Top effective tension (kN) = 130.238
Touchdown effective tension (kN) = 9.733
Top angle from vertical (deg) = 4.286
Touchdown arc length from End A (m) = 99.500
Touchdown x (m) = 26.500
Agreement with OrcaFlex A01 statics is not established.
```

<svg viewBox="0 0 360 200" width="360" role="img" aria-label="A01 catenary riser elevation, schematic">
  <path stroke="currentColor" fill="none" d="M20 20h320M20 172h320"/>
  <path stroke="currentColor" fill="none" stroke-width="2" d="M50 31Q60 160 172 170H325"/>
  <g fill="currentColor" font-size="11">
    <circle cx="50" cy="31" r="3"/><circle cx="172" cy="170" r="3"/><circle cx="325" cy="170" r="3"/>
    <text x="24" y="15">Waterline 0 m</text>
    <text x="58" y="34">End A, x 2 m, z −7.5 m</text>
    <text x="120" y="160">Touchdown x 26.500 m</text>
    <text x="255" y="160">Anchor x 57 m</text>
    <text x="24" y="190">Seabed −100 m (grounded line at −99.822 m)</text>
  </g>
</svg>

## Basis and limits

All deck readings are cited from the [public A01 catenary model](../../orcaflex/examples/modular/A01/A01%20Catenary%20riser/master.yml).
The include numbers refer to that file's list. The parser checks the model
digest before applying these assumptions.

| Source | Cited inputs |
|---|---|
| 03 | Water depth 100 m, flat seabed, sea water density 1.025 t/m³ |
| 05 | Line type `10" flexible variable Cd`: mass 0.1842262 t/m, OD 0.3556 m, ID 0.254 m |
| 06 | Vessel at x = −35 m, z = 0 m with zero rotation |
| 07 | End A on the vessel at (37, 0, −7.5) m; End B `Anchored` at x = 57 m, 0.1778 m above the seabed; sections 90 + 20 + 20 m; contents density 1 t/m³ |

Table 1. Inputs read from the A01 catenary deck.

The submerged weight is w = (m + ρc·Ai − ρw·Ao)·g with g = 9.80665 m/s².
End A sits h = 92.322 m above the grounded line and the anchor is 55 m
downstream. With a = H/w the suspended length is s = √(h(h + 2a)) and its
reach is a·acosh(1 + h/a); the grounded length L − s closes the 55 m span.
The top effective tension is H + w·h.

Assumed and omitted: bending stiffness, axial stretch, seabed stiffness and
friction, the 0.7 m/s current and the hydrodynamic loads. The OrcaFlex model
includes them, so its End A declination (171.5° in the deck is the initial
end orientation, not a solved value) and solved tensions will differ. The
assumed comparison criterion in #3957 is top effective tension within 2 % and
touchdown position within 1 % of suspended length. No solver values are
available to assess it.

The lazy-wave example (`A01 Lazy wave riser`) is not yet covered; it needs a
segment-wise solution with the buoyancy modules and the 270° vessel heading.

The independent test integrates dx/ds = H/T and dz/ds = V/T over the
suspended arc by quadrature and checks that the solved horizontal tension
closes the height and the span to 1e-6 m.

## Reproduce

From the repository root with the Python 3.12 test environment active, run

```sh
PYTHONPATH=src python -m digitalmodel.subsea.catenary_riser.a01_catenary --check
PYTHONPATH=src python -m pytest tests/subsea/catenary_riser/test_a01_catenary.py -q
```

## Run-it-yourself prompt

Recompute the submerged weight from the A01 line type and contents, solve the
grounded catenary for the 92.322 m height and 55 m span with 130 m of line,
and list which omitted effects (current, bending stiffness, stretch, seabed
stiffness) should move the OrcaFlex top tension and touchdown point, and in
which direction.
