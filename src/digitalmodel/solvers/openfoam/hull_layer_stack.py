"""Absolute snappyHexMesh layer stacks measured against the cell outside them.

Issue #2032: one absolute spec (8 layers, expansionRatio 1.2, first layer
6.385e-3 m) grew on refined appendages and collapsed on the level-0 hull. The
first layer is the same everywhere; what changes is the jump from the stack's
last layer to the undistorted cell outside it. With ``relativeSizes true`` and
``finalLayerThickness 0.7`` that jump is 1 / 0.7 by construction, because the
OpenFOAM spec makes the final layer relative to that outer cell. With an
absolute spec the jump is ``cell / (t1 * r**(n - 1))`` and grows with cell size:
about 1.8 on the boss, 3.6 on the rudder and 14.3 on the hull in that case.

These functions report the requested stack and its ratios to a cell; they do
not predict layer coverage, and they carry no pass/fail limit. A caller that
wants a limit passes it explicitly.

Layer ``k`` (0-based) is ``t1 * r**k``; the stack is
``t1 * (r**n - 1) / (r - 1)``, or ``n * t1`` when ``r == 1``.
"""

import math
from dataclasses import dataclass

from digitalmodel.common.validate import positive

__all__ = [
    "LayerStack",
    "StackAgainstCell",
    "absolute_layer_stack",
    "stack_against_cell",
    "level_for_cell_to_final_ratio",
]


@dataclass(frozen=True)
class LayerStack:
    """Requested absolute stack; thicknesses in metres.

    Every field must be finite and positive, and ``n_layers`` a whole number,
    so a hand-built stack cannot send the level search into an endless loop
    (NaN never compares below a limit).
    """

    first_layer_thickness: float
    expansion_ratio: float
    n_layers: int
    final_layer_thickness: float
    total_thickness: float

    def __post_init__(self):
        for name in ("first_layer_thickness", "expansion_ratio",
                     "final_layer_thickness", "total_thickness"):
            positive(name, getattr(self, name))
        if not positive("n_layers", self.n_layers).is_integer():
            raise ValueError(f"n_layers must be a whole number, got {self.n_layers!r}")


@dataclass(frozen=True)
class StackAgainstCell:
    """Dimensionless ratios of one stack to one outer cell size."""

    cell_size: float
    cell_to_first: float
    cell_to_final: float
    stack_to_cell: float


def absolute_layer_stack(first_layer_thickness, expansion_ratio, n_layers) -> LayerStack:
    """Final-layer and total thickness of an absolute layer spec.

    Accepts finite positive real scalars (Python or NumPy) for the thickness
    [m] and the ratio, and a positive whole number for ``n_layers``; refuses
    booleans, NaN, inf, None, text, complex and masked values, and a stack
    whose thickness overflows a float.
    """
    t1 = positive("first_layer_thickness", first_layer_thickness)
    r = positive("expansion_ratio", expansion_ratio)
    n_value = positive("n_layers", n_layers)
    if not n_value.is_integer():
        raise ValueError(f"n_layers must be a whole number, got {n_layers!r}")
    n = int(n_value)
    try:
        final = t1 * math.pow(r, n - 1)
        total = n * t1 if r == 1.0 else t1 * math.expm1(n * math.log(r)) / (r - 1.0)
    except OverflowError:
        final = total = math.inf
    if not (math.isfinite(final) and math.isfinite(total)):
        raise ValueError(f"layer stack overflows a float: t1={t1!r}, r={r!r}, n={n}")
    return LayerStack(t1, r, n, final, total)


def _require_stack(stack) -> LayerStack:
    if not isinstance(stack, LayerStack):
        raise TypeError(f"stack must be a LayerStack, got {type(stack).__name__}")
    return stack


def stack_against_cell(stack: LayerStack, cell_size) -> StackAgainstCell:
    """Ratios of ``stack`` to an outer cell of ``cell_size`` metres (finite, positive)."""
    s = _require_stack(stack)
    h = positive("cell_size", cell_size)
    return StackAgainstCell(
        cell_size=h,
        cell_to_first=h / s.first_layer_thickness,
        cell_to_final=h / s.final_layer_thickness,
        stack_to_cell=s.total_thickness / h,
    )


def level_for_cell_to_final_ratio(background_cell_size, stack: LayerStack, max_cell_to_final):
    """Lowest refinement level whose cell is at most ``max_cell_to_final`` final layers.

    Level ``L`` halves the background cell ``L`` times. A snappy level splits
    a hex in two in every direction. A ``refineMesh`` pass splits only the
    directions its dict selects (the ``hull_resistance`` template selects x
    and y), so ``L`` such passes halve the in-plane size ``L`` times and leave
    the z size alone; the returned cell is then the in-plane size. A ratio within rel_tol 1e-9 of the
    limit counts as meeting it. Both numbers must be finite and positive.
    Returns ``(level, cell_size)``.
    """
    s = _require_stack(stack)
    h0 = positive("background_cell_size", background_cell_size)
    limit = positive("max_cell_to_final", max_cell_to_final)
    level = 0
    while True:
        cell = math.ldexp(h0, -level)
        ratio = cell / s.final_layer_thickness
        if ratio <= limit or math.isclose(ratio, limit, rel_tol=1e-9):
            return level, cell
        level += 1
