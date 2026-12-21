# Mooring tension iteration

`MooringTensionIterator` adjusts mooring line lengths until the static
tensions from OrcaFlex match target pretensions.

## Units

Tension, tension error and axial stiffness `EA` in kN; lengths in m;
convergence tolerance in percent of the target tension with an absolute
floor `min_tolerance` in kN.

## Length update sign

A taut line between fixed end points carries T = EA (Ls - L0) / L0, so
dT/dL0 is about -EA / L0. For a tension error e = T_current - T_target the
first-order update is dL0 = +L0 e / EA: a line that is too tight is
lengthened. `line_manager.calculate_length_updates_ea` and `mooring.py`
`evaluate_line_length_next_iteration` use this sign (issue #4952).

Hand case: EA = 1000 kN, L0 = 100 m, Ls = 101 m gives T = 10 kN. For a
5 kN target, dL0 = 100 x 5 / 1000 = +0.500 m; the exact length is
1000 x 101 / 1005 = 100.4975 m.

## Methods

`method` in the configuration shall be one of `scipy`, `newton_raphson` or
`ea_based`. Any other value raises `ValueError`.

## Convergence

`convergence.tolerance` and `convergence.min_tolerance` set one criterion
used by every check: a line has converged when its error is within the
percentage tolerance or within the absolute floor.

## Solver

The iteration needs the licensed OrcaFlex API (`OrcFxAPI`). Without it,
`OrcaFlexModelInterface()` raises `ImportError`. `use_mock=True` selects a
mock whose tensions come from a simplified sag formula with an artificial
variation; it is for software tests only and its tensions are not
engineering results.

Tests: `tests/solvers/orcaflex/test_mooring_iteration_4952.py`.
