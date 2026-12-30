"""Power flow (load flow) analysis using Newton-Raphson method.

Solves the AC power flow equations for a network of buses and branches,
computing voltage magnitudes, angles, and power flows.

References
----------
Glover, Sarma & Overbye — Power Systems Analysis and Design, 6th ed.
MATPOWER User's Manual — the ``pf.enforce_q_lims`` power flow option: a
generator past a reactive limit is held at that limit, its bus becomes PQ
and the power flow is solved again.
IEEE Std 399 — Recommended Practice for Industrial and Commercial
Power Systems Analysis (Brown Book).
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field
from enum import Enum
from numbers import Real
from typing import Any

import numpy as np


class BusType(Enum):
    """Power system bus classification.

    Attributes
    ----------
    SLACK : str
        Reference bus — fixed voltage magnitude and angle.
    PV : str
        Generator bus — fixed active power and voltage magnitude.
    PQ : str
        Load bus — fixed active and reactive power.
    """

    SLACK = "slack"
    PV = "pv"
    PQ = "pq"


@dataclass
class Bus:
    """Power system bus specification.

    Parameters
    ----------
    bus_id : int
        Unique bus identifier.
    bus_type : BusType
        Bus classification (SLACK, PV, or PQ).
    voltage_pu : float
        Voltage magnitude [per unit].
    angle_rad : float
        Voltage angle [radians].
    p_gen_pu : float
        Active power generation [per unit].
    q_gen_pu : float
        Reactive power generation [per unit].
    p_load_pu : float
        Active power load [per unit].
    q_load_pu : float
        Reactive power load [per unit].
    v_min_pu : float
        Minimum voltage limit [per unit].
    v_max_pu : float
        Maximum voltage limit [per unit].
    q_min_pu, q_max_pu : float or None
        Generator reactive limits [per unit] on ``q_gen_pu``. Applied to a PV
        bus only: a PV bus whose generator would leave them is held at the
        limit as a PQ bus (#7106 F10). None leaves that side unlimited.
    """

    bus_id: int
    bus_type: BusType
    voltage_pu: float = 1.0
    angle_rad: float = 0.0
    p_gen_pu: float = 0.0
    q_gen_pu: float = 0.0
    p_load_pu: float = 0.0
    q_load_pu: float = 0.0
    v_min_pu: float = 0.9
    v_max_pu: float = 1.1
    q_min_pu: float | None = None
    q_max_pu: float | None = None

    def __post_init__(self) -> None:
        self.bus_type = BusType(self.bus_type)
        for name in ("voltage_pu", "angle_rad", "p_gen_pu", "q_gen_pu",
                     "p_load_pu", "q_load_pu"):
            if not math.isfinite(getattr(self, name)):
                raise ValueError(
                    f"bus {self.bus_id}: {name} must be finite, got {getattr(self, name)}"
                )
        for name in ("q_min_pu", "q_max_pu"):
            value = getattr(self, name)
            if value is not None and not math.isfinite(value):
                raise ValueError(
                    f"bus {self.bus_id}: {name} must be finite, got {value}"
                )
        if (self.q_min_pu is not None and self.q_max_pu is not None
                and self.q_min_pu > self.q_max_pu):
            raise ValueError(
                f"bus {self.bus_id}: q_min_pu must be <= q_max_pu, got "
                f"{self.q_min_pu} > {self.q_max_pu}"
            )
        self._validate_voltage_limits()

    def _validate_voltage_limits(self) -> None:
        for name in ("v_min_pu", "v_max_pu"):
            value = getattr(self, name)
            if value is None or not math.isfinite(value):
                raise ValueError(f"bus {self.bus_id}: {name} must be finite, got {value}")
        if self.v_min_pu <= 0:
            raise ValueError(
                f"v_min_pu must be positive, got {self.v_min_pu}"
            )
        if self.v_min_pu > self.v_max_pu:
            raise ValueError(
                f"v_min_pu must be <= v_max_pu, got "
                f"{self.v_min_pu} > {self.v_max_pu}"
            )


@dataclass
class Branch:
    """Transmission line or transformer branch.

    Parameters
    ----------
    from_bus : int
        Sending-end bus ID.
    to_bus : int
        Receiving-end bus ID.
    r_pu : float
        Series resistance [per unit].
    x_pu : float
        Series reactance [per unit].
    b_pu : float
        Total line charging susceptance [per unit].
    tap_ratio : float
        Off-nominal tap ratio (1.0 for lines).
    """

    from_bus: int
    to_bus: int
    r_pu: float
    x_pu: float
    b_pu: float = 0.0
    tap_ratio: float = 1.0

    def __post_init__(self) -> None:
        for name in ("r_pu", "x_pu", "b_pu", "tap_ratio"):
            if not math.isfinite(getattr(self, name)):
                raise ValueError(
                    f"branch {self.from_bus}-{self.to_bus}: {name} must be finite, "
                    f"got {getattr(self, name)}"
                )
        if self.from_bus == self.to_bus:
            raise ValueError(
                f"branch {self.from_bus}-{self.to_bus}: both ends on the same bus"
            )
        if self.r_pu == 0.0 and self.x_pu == 0.0:
            raise ValueError(
                "Branch impedance cannot be zero (r_pu and x_pu both zero)"
            )
        if self.tap_ratio <= 0:
            raise ValueError(
                f"tap_ratio must be positive, got {self.tap_ratio}"
            )


@dataclass
class Network:
    """Power system network model.

    Parameters
    ----------
    buses : list[Bus]
        List of bus specifications.
    branches : list[Branch]
        List of branch specifications.
    base_mva : float
        System base power [MVA].
    """

    buses: list[Bus]
    branches: list[Branch]
    base_mva: float

    def __post_init__(self) -> None:
        bus_ids = [b.bus_id for b in self.buses]
        if len(bus_ids) != len(set(bus_ids)):
            raise ValueError("Network contains duplicate bus_id values")
        known = set(bus_ids)
        for br in self.branches:
            for end in (br.from_bus, br.to_bus):
                if end not in known:
                    raise ValueError(
                        f"branch {br.from_bus}-{br.to_bus}: bus {end} is not in the network"
                    )
        slack_count = sum(
            1 for b in self.buses if b.bus_type == BusType.SLACK
        )
        if slack_count != 1:
            raise ValueError(
                f"Network must have exactly one SLACK bus, found {slack_count}"
            )


@dataclass
class PowerFlowResult:
    """Results from a power flow solution.

    Parameters
    ----------
    converged : bool
        Whether the solver converged within tolerance.
    iterations : int
        Number of iterations performed.
    bus_results : list[dict[str, Any]]
        Per-bus results with keys: bus_id, v_pu, angle_deg,
        p_net_pu, q_net_pu, q_gen_pu (q_net_pu + q_load_pu), v_min_pu,
        v_max_pu, v_status ("low", "high" or "ok" against the bus's
        inclusive voltage limits) and q_limit ("min" or "max" for a PV bus
        held at a reactive limit, else None).
        Empty when ``converged`` is false: the last iterate is not a
        solution.
    branch_results : list[dict[str, Any]]
        Per-branch results with keys: from_bus, to_bus,
        p_flow_pu, q_flow_pu, p_loss_pu, q_loss_pu.
        Empty when ``converged`` is false.
    voltage_violations : list[int]
        Bus IDs whose solved voltage lies outside [v_min_pu, v_max_pu].
    q_limited_buses : list[int]
        PV bus IDs held at a reactive limit (solved as PQ buses).
    """

    converged: bool
    iterations: int
    bus_results: list[dict[str, Any]]
    branch_results: list[dict[str, Any]]
    voltage_violations: list[int] = field(default_factory=list)
    q_limited_buses: list[int] = field(default_factory=list)


def build_ybus(network: Network) -> np.ndarray:
    """Build the bus admittance matrix (Y-bus).

    Parameters
    ----------
    network : Network
        Power system network model.

    Returns
    -------
    np.ndarray
        Complex admittance matrix of shape (n_bus, n_bus).
    """
    n = len(network.buses)
    bus_id_to_idx = {b.bus_id: i for i, b in enumerate(network.buses)}
    ybus = np.zeros((n, n), dtype=complex)

    for br in network.branches:
        i = bus_id_to_idx[br.from_bus]
        j = bus_id_to_idx[br.to_bus]
        z = complex(br.r_pu, br.x_pu)
        y_series = 1.0 / z
        b_half = 1j * br.b_pu / 2.0
        tap = br.tap_ratio

        # Real ideal tap ahead of the pi section: reference-cases.md T1.
        # MATPOWER manual section 3.2, equations (3.1)-(3.2).
        ybus[i, i] += (y_series + b_half) / (tap * tap)
        ybus[j, j] += y_series + b_half
        ybus[i, j] -= y_series / tap
        ybus[j, i] -= y_series / tap

    return ybus


def solve_power_flow(
    network: Network,
    tol: float = 1e-6,
    max_iter: int = 50,
) -> PowerFlowResult:
    """Solve AC power flow using Newton-Raphson method.

    Parameters
    ----------
    network : Network
        Power system network model.
    tol : float
        Convergence tolerance for power mismatches [per unit].
    max_iter : int
        Maximum number of iterations.

    Returns
    -------
    PowerFlowResult
        Solution containing bus voltages, angles, and branch flows.

    Notes
    -----
    PV reactive limits follow MATPOWER's ``pf.enforce_q_lims``: after a
    converged solve, every PV bus whose generator reactive output lies outside
    [q_min_pu, q_max_pu] by more than ``tol`` is held at the violated limit
    as a PQ bus, and the solve is repeated from the last state. A bus is not
    switched back to PV. ``iterations`` counts every Newton step of every
    solve; ``max_iter`` applies to each solve.
    """
    n = len(network.buses)
    bus_id_to_idx = {b.bus_id: i for i, b in enumerate(network.buses)}
    if isinstance(tol, bool) or not isinstance(tol, Real) or not math.isfinite(tol) or tol <= 0:
        raise ValueError("tol must be a positive finite real number")
    ybus = build_ybus(network)
    g = ybus.real
    b = ybus.imag

    # Initial voltage vector. dtype=float: integer bus values must not make
    # integer arrays, which would truncate the updates and a held Q limit.
    v = np.array([bus.voltage_pu for bus in network.buses], dtype=float)
    theta = np.array([bus.angle_rad for bus in network.buses], dtype=float)

    # Scheduled power injections (generation - load)
    p_sched = np.array(
        [bus.p_gen_pu - bus.p_load_pu for bus in network.buses], dtype=float
    )
    q_sched = np.array(
        [bus.q_gen_pu - bus.q_load_pu for bus in network.buses], dtype=float
    )

    # Index sets
    slack_idx = [
        i for i, bus in enumerate(network.buses)
        if bus.bus_type == BusType.SLACK
    ]
    # A zero mismatch on a disconnected island cannot determine its angle.
    pending = slack_idx.copy()
    reached = set(pending)
    while pending:
        for neighbour in np.flatnonzero(ybus[pending.pop()]):
            if neighbour not in reached:
                reached.add(neighbour)
                pending.append(neighbour)
    if len(reached) != n:
        raise ValueError("all buses must be connected to the SLACK bus")

    pv_idx = [
        i for i, bus in enumerate(network.buses)
        if bus.bus_type == BusType.PV
    ]
    pq_idx = [
        i for i, bus in enumerate(network.buses)
        if bus.bus_type == BusType.PQ
    ]

    # Indices for unknowns: theta for PV+PQ, V for PQ only
    pv_pq_idx = sorted(pv_idx + pq_idx)

    q_limit: dict[int, str] = {}
    total_iterations = 0
    while True:
        converged, iteration = _newton_raphson(
            g, b, v, theta, p_sched, q_sched, pv_pq_idx, pq_idx, tol, max_iter
        )
        total_iterations += iteration
        if not converged:
            break
        q_calc = _injections(g, b, v, theta)[1]
        new_limits = False
        for i in list(pv_idx):
            bus = network.buses[i]
            q_gen = q_calc[i] + bus.q_load_pu
            if bus.q_max_pu is not None and q_gen > bus.q_max_pu + tol:
                q_limit[i], q_held = "max", bus.q_max_pu
            elif bus.q_min_pu is not None and q_gen < bus.q_min_pu - tol:
                q_limit[i], q_held = "min", bus.q_min_pu
            else:
                continue
            # Held at the limit: the bus becomes PQ with this reactive output.
            q_sched[i] = q_held - bus.q_load_pu
            pv_idx.remove(i)
            pq_idx = sorted(pq_idx + [i])
            new_limits = True
        if not new_limits:
            break
    iteration = total_iterations

    if not converged:
        # F10 (#7106): the last iterate is not a solution; return no values.
        return PowerFlowResult(
            converged=False,
            iterations=iteration,
            bus_results=[],
            branch_results=[],
        )

    p_calc, q_calc = _injections(g, b, v, theta)
    return _results(network, bus_id_to_idx, v, theta, p_calc, q_calc,
                    q_limit, converged, iteration)


def _injections(g: np.ndarray, b: np.ndarray, v: np.ndarray,
                theta: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """Net active and reactive injections at each bus from V and theta."""
    n = len(v)
    p_calc = np.zeros(n)
    q_calc = np.zeros(n)
    for i in range(n):
        for j in range(n):
            angle_diff = theta[i] - theta[j]
            p_calc[i] += v[i] * v[j] * (
                g[i, j] * math.cos(angle_diff)
                + b[i, j] * math.sin(angle_diff)
            )
            q_calc[i] += v[i] * v[j] * (
                g[i, j] * math.sin(angle_diff)
                - b[i, j] * math.cos(angle_diff)
            )
    return p_calc, q_calc


def _newton_raphson(g, b, v, theta, p_sched, q_sched, pv_pq_idx, pq_idx,
                    tol, max_iter) -> tuple[bool, int]:
    """Newton-Raphson steps on v and theta in place; returns (converged, iterations)."""
    n = len(v)
    converged = False
    iteration = 0

    for iteration in range(1, max_iter + 1):
        # Compute power injections from current V, theta
        p_calc = np.zeros(n)
        q_calc = np.zeros(n)
        for i in range(n):
            for j in range(n):
                angle_diff = theta[i] - theta[j]
                p_calc[i] += v[i] * v[j] * (
                    g[i, j] * math.cos(angle_diff)
                    + b[i, j] * math.sin(angle_diff)
                )
                q_calc[i] += v[i] * v[j] * (
                    g[i, j] * math.sin(angle_diff)
                    - b[i, j] * math.cos(angle_diff)
                )

        # Mismatches
        dp = p_sched - p_calc
        dq = q_sched - q_calc

        # Build mismatch vector [dP(pv+pq), dQ(pq)]
        mismatch = np.concatenate([dp[pv_pq_idx], dq[pq_idx]])

        if np.max(np.abs(mismatch)) < tol:
            converged = True
            break

        # Build Jacobian
        n_pv_pq = len(pv_pq_idx)
        n_pq = len(pq_idx)
        j_dim = n_pv_pq + n_pq
        jacobian = np.zeros((j_dim, j_dim))

        # J1: dP/dtheta (pv+pq rows, pv+pq cols)
        for ri, i in enumerate(pv_pq_idx):
            for ci, j in enumerate(pv_pq_idx):
                if i == j:
                    jacobian[ri, ci] = -q_calc[i] - b[i, i] * v[i] * v[i]
                else:
                    angle_diff = theta[i] - theta[j]
                    jacobian[ri, ci] = v[i] * v[j] * (
                        g[i, j] * math.sin(angle_diff)
                        - b[i, j] * math.cos(angle_diff)
                    )

        # J2: dP/dV (pv+pq rows, pq cols)
        for ri, i in enumerate(pv_pq_idx):
            for ci, j in enumerate(pq_idx):
                col = n_pv_pq + ci
                if i == j:
                    jacobian[ri, col] = (
                        p_calc[i] / v[i] + g[i, i] * v[i]
                    )
                else:
                    angle_diff = theta[i] - theta[j]
                    jacobian[ri, col] = v[i] * (
                        g[i, j] * math.cos(angle_diff)
                        + b[i, j] * math.sin(angle_diff)
                    )

        # J3: dQ/dtheta (pq rows, pv+pq cols)
        for ri, i in enumerate(pq_idx):
            row = n_pv_pq + ri
            for ci, j in enumerate(pv_pq_idx):
                if i == j:
                    jacobian[row, ci] = p_calc[i] - g[i, i] * v[i] * v[i]
                else:
                    angle_diff = theta[i] - theta[j]
                    jacobian[row, ci] = -v[i] * v[j] * (
                        g[i, j] * math.cos(angle_diff)
                        + b[i, j] * math.sin(angle_diff)
                    )

        # J4: dQ/dV (pq rows, pq cols)
        for ri, i in enumerate(pq_idx):
            row = n_pv_pq + ri
            for ci, j in enumerate(pq_idx):
                col = n_pv_pq + ci
                if i == j:
                    jacobian[row, col] = (
                        q_calc[i] / v[i] - b[i, i] * v[i]
                    )
                else:
                    angle_diff = theta[i] - theta[j]
                    jacobian[row, col] = v[i] * (
                        g[i, j] * math.sin(angle_diff)
                        - b[i, j] * math.cos(angle_diff)
                    )

        # Solve J * dx = mismatch
        dx = np.linalg.solve(jacobian, mismatch)

        # Update state
        for ci, i in enumerate(pv_pq_idx):
            theta[i] += dx[ci]
        for ci, i in enumerate(pq_idx):
            v[i] += dx[n_pv_pq + ci]

    return converged, iteration


def _results(network, bus_id_to_idx, v, theta, p_calc, q_calc, q_limit,
             converged, iteration) -> PowerFlowResult:
    """Bus and branch results of a converged solve."""
    # Bus results
    bus_results: list[dict[str, Any]] = []
    voltage_violations: list[int] = []
    for i, bus in enumerate(network.buses):
        bus._validate_voltage_limits()
        v_pu = float(v[i])
        if v_pu < bus.v_min_pu:
            v_status = "low"
        elif v_pu > bus.v_max_pu:
            v_status = "high"
        else:
            v_status = "ok"
        if v_status != "ok":
            voltage_violations.append(bus.bus_id)
        bus_results.append({
            "bus_id": bus.bus_id,
            "v_pu": v_pu,
            "angle_deg": float(math.degrees(theta[i])),
            "p_net_pu": float(p_calc[i]),
            "q_net_pu": float(q_calc[i]),
            "q_gen_pu": float(q_calc[i] + bus.q_load_pu),
            "v_min_pu": bus.v_min_pu,
            "v_max_pu": bus.v_max_pu,
            "v_status": v_status,
            "q_limit": q_limit.get(i),
        })

    # Branch results
    branch_results: list[dict[str, Any]] = []
    for br in network.branches:
        i = bus_id_to_idx[br.from_bus]
        j = bus_id_to_idx[br.to_bus]
        z = complex(br.r_pu, br.x_pu)
        y_series = 1.0 / z
        b_half = 1j * br.b_pu / 2.0
        tap = br.tap_ratio

        vi = v[i] * np.exp(1j * theta[i])
        vj = v[j] * np.exp(1j * theta[j])

        # Bus-side terminal current (reference-cases.md T2-T3).
        i_ij = ((vi / tap - vj) * y_series + (vi / tap) * b_half) / tap
        # Current from j to i
        i_ji = (vj - vi / tap) * y_series + vj * b_half

        s_ij = vi * np.conj(i_ij)
        s_ji = vj * np.conj(i_ji)

        p_loss = float(s_ij.real + s_ji.real)
        q_loss = float(s_ij.imag + s_ji.imag)

        branch_results.append({
            "from_bus": br.from_bus,
            "to_bus": br.to_bus,
            "p_flow_pu": float(s_ij.real),
            "q_flow_pu": float(s_ij.imag),
            "p_loss_pu": p_loss,
            "q_loss_pu": q_loss,
        })

    return PowerFlowResult(
        converged=converged,
        iterations=iteration,
        bus_results=bus_results,
        branch_results=branch_results,
        voltage_violations=voltage_violations,
        q_limited_buses=[network.buses[i].bus_id for i in sorted(q_limit)],
    )
