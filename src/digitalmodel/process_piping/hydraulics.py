"""Looped pipe-network hydraulics: Darcy-Weisbach pipes solved by Hardy Cross.

Third slice of issue #5826. SI units: flow in m3/s, length and head in m.

* Pipe head loss h = (f L / D + sum K) V^2 / (2 g), signed with the flow
  direction. The Darcy friction factor f is Colebrook-White (reuses
  ``water_pipelines.rising_main.colebrook_white_friction_factor``),
  Swamee-Jain (reuses ``common.hydraulics.swamee_jain_friction_factor``) or a
  fixed value stated per pipe. Below Re = 2300 both correlations return the
  laminar 64/Re.
* A pipe given a Hazen-Williams C takes its friction head from the SI form
  h_f = 10.67 L |Q|^1.852 / (C^1.852 D^4.8704) (reuses
  ``water_pipelines.rising_main.hazen_williams_head_loss``) instead of the
  network's Darcy correlation; its reported friction factor is the Darcy f
  giving the same head. Hazen-Williams ignores viscosity and suits water at
  ordinary temperature in turbulent flow; a pipe above 3 m/s is warned.
* ``solve_network`` balances a network of any topology (trees and loops) for
  fixed nodal demands by the Hardy Cross loop-correction method (Cross 1936,
  University of Illinois Engineering Experiment Station Bulletin 286). The
  independent loops are the fundamental cycles of a spanning tree, so the
  caller states only pipes and demands. Each loop correction is
  dQ = -sum(s h) / sum(c), where c is the classic Hardy Cross correction
  slope, not the exact derivative dh/dQ: c = 2 (hf + hm) / Q with f held
  constant (turbulent or fixed f; it omits df/dQ, so for Colebrook pipes it
  exceeds the true derivative, e.g. 60.58 against 58.21 s/m2), and
  c = (hf + 2 hm) / Q when the friction is laminar. At Q = 0 the
  Hagen-Poiseuille slope 128 nu L / (g pi D^4) is substituted for every pipe,
  including fixed-f pipes whose true derivative there is zero, so the loop
  denominator never vanishes. The slope only sets the step size: the
  converged flows satisfy the loop energy balance whatever slope is used.
* ``network_system_curve`` wraps a solved network as a system curve
  H(Q) = static head + head difference between a source and a sink node, so
  ``water_pipelines.rising_main.pump_duty_point`` intersects it with a
  tabulated pump curve.

Limits: incompressible, isothermal, steady flow; no pumps or valves inside
the network (put the pump between source and sink with the system curve);
transitional flow (2300 <= Re < 4000) is reported in ``warnings`` and uses
the turbulent correlation. Fixed-head reservoirs inside the network are not
modelled: one reference node carries the stated head.
"""

from __future__ import annotations

import math
import sys
from collections import deque
from dataclasses import dataclass, field
from fractions import Fraction
from numbers import Integral, Real
from typing import Any, Literal, Mapping, Sequence

from digitalmodel.common import validate
from digitalmodel.common.hydraulics import swamee_jain_friction_factor
from digitalmodel.common.limits import within_limit
from digitalmodel.water_pipelines.rising_main import (
    WATER_20C,
    Fluid,
    colebrook_white_friction_factor,
    hazen_williams_head_loss,
)

GRAVITY_M_S2 = 9.80665  # standard gravity (CGPM 1901)
LAMINAR_LIMIT_RE = 2300.0
TURBULENT_LIMIT_RE = 4000.0
HW_FLOW_EXPONENT = 1.852  # Hazen-Williams h_f proportional to Q^1.852
HW_VELOCITY_LIMIT_M_S = 3.0  # same warning limit as rising_main

FrictionMethod = Literal["colebrook", "swamee_jain"]


def _real(name: str, value) -> float:
    """Finite float; Python and NumPy reals pass, bool, text and NaN do not.

    The Real test keeps refusing Decimal, 0-d arrays and masked values as
    before; ``validate.finite`` then refuses NumPy timedelta64 and NaT (which
    pass the Real test) and integers too large for a float, all as ValueError.
    """
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number, got {value!r}")
    try:
        return validate.finite(name, value)
    except TypeError as exc:
        raise ValueError(f"{name} must be a real number, got {value!r}") from exc


def _positive(name: str, value) -> float:
    x = _real(name, value)
    if x <= 0:
        raise ValueError(f"{name} must be positive, got {value!r}")
    return x


def _nonnegative(name: str, value) -> float:
    x = _real(name, value)
    if x < 0:
        raise ValueError(f"{name} must not be negative, got {value!r}")
    return x


def friction_factor(
    reynolds: float, relative_roughness: float, method: FrictionMethod = "colebrook"
) -> float:
    """Darcy friction factor: 64/Re below Re = 2300, else Colebrook-White or Swamee-Jain.

    Swamee-Jain is explicit; over 1e-6 <= k/D <= 1e-2 and 5e3 <= Re <= 1e8 it
    differs from Colebrook-White by at most 3 % (largest at Re = 5e3,
    k/D = 1e-2: 2.83 %; see ``tests/process_piping/test_hydraulics.py``).
    """
    re = _positive("reynolds", reynolds)
    eps = _nonnegative("relative_roughness", relative_roughness)
    if method == "colebrook":
        return colebrook_white_friction_factor(re, eps)
    if method == "swamee_jain":
        return swamee_jain_friction_factor(re, eps)
    raise ValueError(f"method must be 'colebrook' or 'swamee_jain', got {method!r}")


def minor_loss_head(velocity_m_s: float, k: float) -> float:
    """Minor (fitting) head loss K V^2 / (2 g) in m."""
    v = _real("velocity_m_s", velocity_m_s)
    return _nonnegative("k", k) * v * v / (2.0 * GRAVITY_M_S2)


@dataclass(frozen=True)
class Pipe:
    """One pipe from node ``start`` to node ``end``; positive flow runs start -> end.

    ``friction_factor`` fixes the Darcy f for this pipe (constant with flow);
    when None, f comes from the network's correlation and ``roughness_m``.
    ``hazen_williams_c`` (a positive real C) makes the friction head
    Hazen-Williams instead; it may not be combined with ``friction_factor``.
    """

    start: str
    end: str
    length_m: float
    diameter_m: float
    roughness_m: float = 0.0
    minor_loss_k: float = 0.0
    friction_factor: float | None = None
    name: str = ""
    hazen_williams_c: float | None = None

    def __post_init__(self) -> None:
        for node in (self.start, self.end):
            if not isinstance(node, str) or not node.strip():
                raise ValueError("pipe node IDs must be nonblank strings")
        if self.start == self.end:
            raise ValueError(f"pipe {self.label} starts and ends at node {self.start!r}")
        object.__setattr__(self, "length_m", _positive("length_m", self.length_m))
        object.__setattr__(self, "diameter_m", _positive("diameter_m", self.diameter_m))
        object.__setattr__(self, "roughness_m", _nonnegative("roughness_m", self.roughness_m))
        object.__setattr__(self, "minor_loss_k", _nonnegative("minor_loss_k", self.minor_loss_k))
        if self.friction_factor is not None:
            object.__setattr__(
                self, "friction_factor", _positive("friction_factor", self.friction_factor)
            )
        if self.hazen_williams_c is not None:
            if self.friction_factor is not None:
                raise ValueError(
                    f"pipe {self.label}: give friction_factor or hazen_williams_c, not both"
                )
            object.__setattr__(
                self, "hazen_williams_c", _positive("hazen_williams_c", self.hazen_williams_c)
            )

    @property
    def label(self) -> str:
        return self.name or f"{self.start}->{self.end}"

    @property
    def area_m2(self) -> float:
        return math.pi * self.diameter_m**2 / 4.0

    def resistance(self, friction: float) -> float:
        """r in s2/m5 with h = r Q|Q| for a Darcy f held at ``friction``."""
        friction = _positive("friction", friction)
        d = self.diameter_m
        return (friction * self.length_m / d + self.minor_loss_k) * 8.0 / (
            GRAVITY_M_S2 * math.pi**2 * d**4
        )


@dataclass(frozen=True)
class PipeFlow:
    """Head loss of one pipe at one flow; signs follow the flow."""

    flow_m3_s: float
    velocity_m_s: float
    reynolds: float
    friction_factor: float
    friction_head_m: float
    minor_head_m: float
    slope_s_m2: float  # Hardy Cross correction slope, not exact dh/dQ (see pipe_head_loss)

    @property
    def head_loss_m(self) -> float:
        return self.friction_head_m + self.minor_head_m


def pipe_head_loss(
    pipe: Pipe,
    flow_m3_s: float,
    *,
    fluid: Fluid = WATER_20C,
    method: FrictionMethod = "colebrook",
) -> PipeFlow:
    """Signed Darcy-Weisbach friction plus minor head loss for ``pipe`` at ``flow_m3_s``.

    ``slope_s_m2`` is the approximate Hardy Cross correction slope, not the
    exact derivative dh/dQ: 2 (hf + hm) / Q with f held constant when the
    friction is turbulent or fixed, (hf + 2 hm) / Q when it is laminar. It
    omits df/dQ, so for a Colebrook pipe it is larger than the true
    derivative. Zero flow gives zero loss and, for every pipe, the laminar
    Hagen-Poiseuille slope 128 nu L / (g pi D^4) as a stand-in (the true
    derivative of a fixed-f loss r Q|Q| is zero there), so the loop
    correction never divides by zero. A Hazen-Williams pipe has slope
    (1.852 hf + 2 hm) / Q, the exact derivative, and f is the equivalent
    Darcy factor (NaN at zero flow, at a flow so small that its velocity
    head or (L/D) x velocity head is below the smallest normal float, and at
    a flow so large that (L/D) x velocity head overflows).

    Accepted inputs: ``flow_m3_s`` and ``fluid.kinematic_viscosity`` are finite
    real scalars (Python int or float, NumPy integer or float), the viscosity
    positive. bool, None, text, complex, Decimal, 0-d arrays, masked values,
    NaN, inf, dates, times, timedeltas (NumPy timedelta64 and NaT included) and
    integers too large for a float raise ValueError.
    """
    q = _real("flow_m3_s", flow_m3_s)
    nu = _positive("kinematic_viscosity", fluid.kinematic_viscosity)
    d, length = pipe.diameter_m, pipe.length_m
    v = q / pipe.area_m2
    re = abs(v) * d / nu
    if q == 0.0:
        slope = 128.0 * nu * length / (GRAVITY_M_S2 * math.pi * d**4)
        f = pipe.friction_factor if pipe.friction_factor is not None else math.nan
        return PipeFlow(0.0, 0.0, 0.0, f, 0.0, 0.0, slope)
    velocity_head = math.copysign(v * v / (2.0 * GRAVITY_M_S2), q)
    hm = pipe.minor_loss_k * velocity_head
    if pipe.hazen_williams_c is not None:
        hw = hazen_williams_head_loss(abs(q), d, length, pipe.hazen_williams_c)
        hf = math.copysign(hw.friction_head_m, q)
        # #7112 F1 and its #7192 follow-up: the divisor is (L/D) x velocity head.
        # A subnormal velocity head or divisor has lost precision, and with
        # L < D it can round to zero; at the top of the range the divisor can
        # overflow to inf, which gave f = 0.0. f is NaN unless both are normal
        # (finite and at least the smallest normal float).
        denom = length / d * velocity_head
        if math.isfinite(denom) and min(abs(velocity_head), abs(denom)) >= sys.float_info.min:
            f = hf / denom
        else:
            f = math.nan
        slope = (HW_FLOW_EXPONENT * hf + 2.0 * hm) / q
        return PipeFlow(q, v, re, f, hf, hm, slope)
    if pipe.friction_factor is not None:
        f = pipe.friction_factor
    else:
        f = friction_factor(re, pipe.roughness_m / d, method)
    hf = f * length / d * velocity_head
    laminar = pipe.friction_factor is None and re < LAMINAR_LIMIT_RE
    # f held constant: laminar friction is linear in Q, else quadratic; minor loss quadratic
    slope = (hf if laminar else 2.0 * hf) / q + 2.0 * hm / q
    return PipeFlow(q, v, re, f, hf, hm, slope)


@dataclass(frozen=True)
class NetworkResult:
    """Balanced network: per-pipe results in input order, node heads, loop residuals."""

    pipes: tuple[Pipe, ...]
    flows_m3_s: tuple[float, ...]
    head_losses_m: tuple[float, ...]
    velocities_m_s: tuple[float, ...]
    reynolds: tuple[float, ...]
    friction_factors: tuple[float, ...]
    node_heads_m: Mapping[str, float]
    loops: tuple[tuple[tuple[int, int], ...], ...]  # (pipe index, +1/-1) per loop
    iterations: int
    max_loop_residual_m: float
    max_continuity_error_m3_s: float
    warnings: tuple[str, ...] = field(default=())

    def flow(self, label: str) -> float:
        """Flow of the one pipe with this name (or ``start->end`` label).

        Raises KeyError when no pipe has the label and ValueError when more
        than one does (for example unnamed parallel pipes); use
        ``flows_m3_s[i]`` with the pipe's input index for those.
        """
        hits = [i for i, p in enumerate(self.pipes) if p.label == label]
        if not hits:
            raise KeyError(label)
        if len(hits) > 1:
            raise ValueError(
                f"label {label!r} is shared by pipes {hits}; name the pipes "
                "or use flows_m3_s[index]"
            )
        return self.flows_m3_s[hits[0]]


def _spanning_tree(nodes: list[str], pipes: Sequence[Pipe], root: str):
    adjacency: dict[str, list[tuple[int, str]]] = {n: [] for n in nodes}
    for i, p in enumerate(pipes):
        adjacency[p.start].append((i, p.end))
        adjacency[p.end].append((i, p.start))
    parent: dict[str, tuple[str, int] | None] = {root: None}
    order = [root]
    queue = deque([root])
    tree_edges: set[int] = set()
    while queue:
        n = queue.popleft()
        for i, m in adjacency[n]:
            if m not in parent:
                parent[m] = (n, i)
                tree_edges.add(i)
                order.append(m)
                queue.append(m)
    missing = sorted(set(nodes) - set(parent))
    if missing:
        raise ValueError(f"network is not connected: no path from {root!r} to {missing}")
    return parent, order, tree_edges


def _path_to_root(node: str, parent) -> list[str]:
    path = [node]
    while parent[path[-1]] is not None:
        path.append(parent[path[-1]][0])
    return path


def _fundamental_loops(pipes: Sequence[Pipe], parent, tree_edges) -> list[list[tuple[int, int]]]:
    """One loop per chord: chord start -> end, then back to start along the tree."""
    loops = []
    for i, p in enumerate(pipes):
        if i in tree_edges:
            continue
        a, b = _path_to_root(p.end, parent), _path_to_root(p.start, parent)
        common = set(a) & set(b)
        loop = [(i, 1)]
        # from chord end up to the common ancestor
        for n in a:
            if n in common:
                apex = n
                break
            up, k = parent[n]
            loop.append((k, 1 if pipes[k].start == n else -1))
        # from the common ancestor down to the chord start
        down = []
        for n in b:
            if n == apex:
                break
            up, k = parent[n]
            down.append((k, 1 if pipes[k].start == up else -1))
        loop.extend(reversed(down))
        loops.append(loop)
    return loops


_FIRST_NODE: Any = object()


def solve_network(
    pipes: Sequence[Pipe],
    demands_m3_s: Mapping[str, float],
    *,
    reference_node: str = _FIRST_NODE,
    reference_head_m: float = 0.0,
    fluid: Fluid = WATER_20C,
    method: FrictionMethod = "colebrook",
    tolerance_m: float = 1e-9,
    max_iterations: int = 500,
) -> NetworkResult:
    """Balance ``pipes`` for nodal ``demands_m3_s`` (outflow positive, inflow negative).

    Demands must sum to zero within 1e-12 of the largest demand; nodes not in
    ``demands_m3_s`` have zero demand. Node heads are piezometric heads relative
    to ``reference_node`` (default: the first pipe's start) at
    ``reference_head_m``; pressure head is node head minus node elevation.

    Supply connected Pipe instances, a mapping of node names to finite real
    demands, a finite reference head and, if given, a network node name.
    Density, kinematic viscosity and tolerance must be finite and positive.
    Positive bulk modulus includes +infinity for incompressible flow.
    The iteration limit is a positive integer. Methods are colebrook and swamee_jain.
    Python and NumPy real scalars are supported. Booleans, masked or missing
    values, text, dates, times, durations and complex numbers are refused.

    Each loop must balance within tolerance_m. Nonzero Hazen-Williams
    flows require Re >= 2300. Tree-only flows use exact demand sums. For
    loops, refine low-Re flows along the combined sweep correction. Only
    flows within 1e-12 of the local loop peak count as numerical zero.
    Keep the residual for continuity.
    Raises RuntimeError when ``max_iterations`` sweeps do not converge.
    """
    pipes = tuple(pipes)
    if not pipes:
        raise ValueError("pipes must hold at least one pipe")
    for p in pipes:
        if not isinstance(p, Pipe):
            raise ValueError(f"pipes must be Pipe instances, got {p!r}")
    if not isinstance(demands_m3_s, Mapping):
        raise ValueError("demands_m3_s must map nodes to flows")
    if not isinstance(method, str) or method not in ("colebrook", "swamee_jain"):
        raise ValueError("method must be colebrook or swamee_jain")
    if not isinstance(fluid, Fluid):
        raise ValueError("fluid must be a Fluid")
    _positive("density", fluid.density)
    if not validate.real("bulk_modulus", fluid.bulk_modulus) > 0:
        raise ValueError("bulk_modulus must be positive")
    tol = _positive("tolerance_m", tolerance_m)
    if not isinstance(max_iterations, Integral):
        raise ValueError("max_iterations must be a positive integer")
    _positive("max_iterations", max_iterations)
    h_ref = _real("reference_head_m", reference_head_m)

    nodes: list[str] = []
    for p in pipes:
        for n in (p.start, p.end):
            if n not in nodes:
                nodes.append(n)
    demand = {n: 0.0 for n in nodes}
    for n, q in demands_m3_s.items():
        if not isinstance(n, str) or n not in demand:
            raise ValueError(f"demand at node {n!r}, which no pipe connects")
        demand[n] = _real(f"demands_m3_s[{n!r}]", q)
    scale = max((abs(q) for q in demand.values()), default=0.0)
    imbalance = math.fsum(demand.values())
    relative_tol = 1e-12
    if abs(imbalance) > relative_tol * scale:
        raise ValueError(f"demands must sum to zero, got {imbalance!r} m3/s")

    root = pipes[0].start if reference_node is _FIRST_NODE else reference_node
    if not isinstance(root, str) or root not in demand:
        raise ValueError(f"reference_node {root!r} is not a network node")
    parent, order, tree_edges = _spanning_tree(nodes, pipes, root)
    loops = _fundamental_loops(pipes, parent, tree_edges)

    # Initial flows: chords zero, tree flows carry each subtree's demand.
    flows = [0.0] * len(pipes)
    # Sum the validated binary floats exactly, including across nested
    # branches. Rounding a child subtotal can create or erase a tiny flow.
    subtree = {n: Fraction(q) for n, q in demand.items()}
    for n in reversed(order[1:]):
        up, k = parent[n]
        flows[k] = float(subtree[n] if pipes[k].start == up else -subtree[n])
        subtree[up] += subtree[n]

    def state(i: int) -> PipeFlow:
        return pipe_head_loss(pipes[i], flows[i], fluid=fluid, method=method)

    # Trees and networks without demand need only the final flow check.
    active_loops = loops if scale else []
    sweeps = range(1, int(max_iterations) + 1) if active_loops else (0,)
    for iterations in sweeps:
        settled = True
        changes = [0.0] * len(pipes)
        for loop in active_loops:
            states = [(s, state(i)) for i, s in loop]
            num = math.fsum(s * st.head_loss_m for s, st in states)
            den = math.fsum(st.slope_s_m2 for _, st in states)
            dq = -num / den
            if abs(dq) > math.fsum(math.ulp(st.flow_m3_s) for _, st in states):
                settled = False
            for i, s in loop:
                changes[i] += s * dq
                flows[i] += s * dq

        # A later loop can move a shared pipe again. Test the actual flows
        # after the whole sweep, using the tightest incident loop.
        results = [state(i) for i in range(len(pipes))]
        errors = (
            abs(math.fsum(s * results[i].head_loss_m for i, s in loop))
            for loop in active_loops
        )
        residual = max(errors, default=0.0)
        if residual > tol:
            continue

        flow_resolution: dict[int, float] = {}
        for loop in active_loops:
            zero = relative_tol * max(abs(flows[i]) for i, _ in loop)
            for i, _ in loop:
                flow_resolution[i] = min(flow_resolution.get(i, zero), zero)
        for i, (pipe, result) in enumerate(zip(pipes, results)):
            if (pipe.hazen_williams_c is not None
                    and not within_limit(LAMINAR_LIMIT_RE, result.reynolds)
                    and abs(flows[i]) > flow_resolution.get(i, 0.0)):
                if i not in flow_resolution or settled:
                    raise ValueError(f"{pipe.label}: laminar flow outside Hazen-Williams range")
                break
        else:
            break

        # Shared pipes can make successive loop corrections nearly cancel.
        # Their sum is itself a circulation. Apply the same Hardy Cross
        # step along it, then recheck the full network on the next sweep.
        peak = max(map(abs, changes))  # each loop has a unique chord
        direction = [dq / peak for dq in changes]
        num = math.fsum(d * r.head_loss_m for d, r in zip(direction, results))
        den = math.fsum(d * d * r.slope_s_m2 for d, r in zip(direction, results))
        step = -num / den
        for i, d in enumerate(direction):
            flows[i] += d * step
    else:
        raise RuntimeError(
            f"Hardy Cross did not converge in {max_iterations} sweeps; "
            f"largest loop residual {residual:.3e} m"
        )

    heads = {root: h_ref}
    for n in order[1:]:
        up, k = parent[n]
        h = results[k].head_loss_m
        heads[n] = heads[up] - h if pipes[k].start == up else heads[up] + h

    continuity = {n: -demand[n] for n in nodes}
    for p, q in zip(pipes, flows):
        continuity[p.end] += q
        continuity[p.start] -= q
    warnings = tuple(
        f"pipe {i} ({p.label}): transitional flow, Re = {r.reynolds:.0f}; friction factor uncertain"
        for i, (p, r) in enumerate(zip(pipes, results))
        if p.friction_factor is None
        and p.hazen_williams_c is None
        and LAMINAR_LIMIT_RE <= r.reynolds < TURBULENT_LIMIT_RE
    ) + tuple(
        f"pipe {i} ({p.label}): velocity {abs(r.velocity_m_s):.2f} m/s above 3 m/s; "
        "Hazen-Williams is outside its usual range"
        for i, (p, r) in enumerate(zip(pipes, results))
        if p.hazen_williams_c is not None and abs(r.velocity_m_s) > HW_VELOCITY_LIMIT_M_S
    )
    return NetworkResult(
        pipes=pipes,
        flows_m3_s=tuple(flows),
        head_losses_m=tuple(r.head_loss_m for r in results),
        velocities_m_s=tuple(r.velocity_m_s for r in results),
        reynolds=tuple(r.reynolds for r in results),
        friction_factors=tuple(r.friction_factor for r in results),
        node_heads_m=heads,
        loops=tuple(tuple(loop) for loop in loops),
        iterations=iterations,
        max_loop_residual_m=residual,
        max_continuity_error_m3_s=max(abs(c) for c in continuity.values()),
        warnings=warnings,
    )


@dataclass(frozen=True)
class NetworkSystemCurve:
    """System curve of a network between ``source`` and ``sink`` nodes.

    ``head(Q)`` = ``static_head_m`` + head at ``source`` - head at ``sink``
    with Q entering at ``source`` and leaving at ``sink``. Duck-types the
    ``SystemCurve.head`` used by ``rising_main.pump_duty_point``.
    """

    pipes: tuple[Pipe, ...]
    source: str
    sink: str
    static_head_m: float = 0.0
    fluid: Fluid = WATER_20C
    method: FrictionMethod = "colebrook"

    def __post_init__(self) -> None:
        object.__setattr__(self, "pipes", tuple(self.pipes))
        object.__setattr__(self, "static_head_m", _real("static_head_m", self.static_head_m))
        # Refuse here what solve_network would refuse later (F10, #7112): a
        # curve that cannot be evaluated is not built.
        if not self.pipes:
            raise ValueError("pipes must hold at least one pipe")
        nodes = set()
        for p in self.pipes:
            if not isinstance(p, Pipe):
                raise ValueError(f"pipes must be Pipe instances, got {p!r}")
            nodes.update((p.start, p.end))
        for role, node in (("source", self.source), ("sink", self.sink)):
            try:
                known = node in nodes
            except TypeError:
                known = False
            if not known:
                raise ValueError(f"{role} {node!r} is not a network node")
        if self.source == self.sink:
            raise ValueError("source and sink must differ")
        if not isinstance(self.fluid, Fluid):
            raise ValueError(f"fluid must be a Fluid, got {self.fluid!r}")
        if self.method not in ("colebrook", "swamee_jain"):
            raise ValueError(f"method must be 'colebrook' or 'swamee_jain', got {self.method!r}")

    def solve(self, flow_m3_s: float) -> NetworkResult:
        q = _nonnegative("flow_m3_s", flow_m3_s)
        return solve_network(
            self.pipes,
            {self.source: -q, self.sink: q},
            reference_node=self.source,
            fluid=self.fluid,
            method=self.method,
        )

    def head(self, flow_m3_s: float) -> float:
        """Required pump head [m] at ``flow_m3_s``."""
        result = self.solve(flow_m3_s)
        return self.static_head_m + result.node_heads_m[self.source] - result.node_heads_m[self.sink]


def network_system_curve(
    pipes: Sequence[Pipe],
    source: str,
    sink: str,
    *,
    static_head_m: float = 0.0,
    fluid: Fluid = WATER_20C,
    method: FrictionMethod = "colebrook",
) -> NetworkSystemCurve:
    """Build a ``NetworkSystemCurve``; see that class."""
    return NetworkSystemCurve(tuple(pipes), source, sink, static_head_m, fluid, method)
