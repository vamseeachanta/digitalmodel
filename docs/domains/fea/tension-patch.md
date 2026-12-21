# Solid displacement transfer in a tension block

The [step 9](mesh-machine-plan.md#3-ten-bounded-prs-with-hand-worked-acceptance-tests)
fixture checks affine transfer in a homogeneous elastic solid. Native stress,
reaction and cut sensitivity are **not established** without CalculiX 2.22.
Nozzle submodelling in curves still requires a separate nozzle cut study.

## Hand check

For uniaxial tension of 100 MPa, E = 200000 MPa and Poisson ratio 0.3,
the axial strain is 100 / 200000 = 0.0005. Both transverse strains are
−0.3 × 0.0005 = −0.00015. In global coordinates measured in mm,
the displacement in mm is (0.0005x, −0.00015y, −0.00015z).
At (200, 5, 10) mm this gives (0.1, −0.00075, −0.0015) mm.
The end force is 100 N/mm² × 100 mm² = 10000 N.

## Fixture and evidence

The synthetic global block spans x = 0 to 300 mm and y and z = 0 to 10 mm.
Ten C3D8 elements each span 30 mm along x and the full section. Each
coordinate plane through the origin restrains only its normal displacement.
The four nodes on the right end each carry 2500 N along +x.

The local blocks use 5 mm cubes. The cuts at x = 100 and 200 mm move
outward to 70 and 230 mm. All cuts lie inside source elements.
`map_cuts` takes global nodal displacements in deck order. It applies
trilinear interpolation and records cut positions, coverage, local node ID,
parent element ID and the three signed translations. Each pair requires
18 of 18 nodes and 54 prescribed components. The local decks apply no
additional loads or side restraints.

Run the fixture with Python 3.12 from the repository root.

```sh
PYTHONPATH=src python -m pytest -q -rs tests/solvers/fea/test_tension_patch.py
```

The offline tests supply the hand field and check the deck. The native
test solves the global deck first and transfers its FRD displacements.
It requires one converged static increment per deck. The
[CalculiX DAT output](https://github.com/Dhondtguido/CalculiX/blob/cff1bb12/src/printout.f)
supplies end forces and integration-point stresses. The left reaction is
−10000 N in each model. The right cut reaction is +10000 N locally.
The 1% checks use 100 N for force and 1 MPa for stress, including components
with zero targets. Moving the cuts may change each stress component by at
most 1 MPa at each of the 80 × 8 matching integration points.
