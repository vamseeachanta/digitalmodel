# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# ABOUTME: Time-domain finite difference solver for sucker rod wave equation.
# ABOUTME: Provides comparison against Gibbs analytical solver for validation.

import numpy as np
from scipy.signal import savgol_filter
from typing import Optional, Tuple
from digitalmodel.common import validate
from .solver_guards import annotate_results, validate_stroke
from .models import (
    DynacardAnalysisContext, CardData, AnalysisResults,
)


class FiniteDifferenceSolver:
    """
    Time-domain finite difference solver for the sucker rod wave equation.
    Ported from the legacy implementation in an operator's well-management system.

    Propagates rho A (u_tt + c u_t) = (EA u_x)_x after static weight removal.

    Uses explicit finite difference scheme marching from surface (x=0)
    to pump (x=L) at each time step.
    """

    def __init__(self, context: DynacardAnalysisContext):
        """Initialize the finite difference solver.

        Args:
            context: Complete well analysis context including surface card,
                rod string, pump, and solver configuration parameters.
        """
        self.ctx = context
        self.results = AnalysisResults()

        # Solver parameters
        self.num_nodes: int = context.calc_params.num_finite_difference_nodes
        self.fluid_damping: Optional[Tuple[float, float]] = None  # (upstroke, downstroke)
        self.remove_jumps: bool = True
        self.include_gravity: bool = True
        self.savgol_window: int = 0
        self.savgol_polyorder: int = 5

    def solve(self) -> AnalysisResults:
        """Solve one uniformly sampled cycle, preserving optional closure.

        Require at least three paired finite real position and load samples
        excluding closure. Require positive SPM, rod lengths, diameters, moduli,
        densities and dry line weights. Fluid density, section damping and the
        optional pair of damping rates must be nonnegative. Use at least two
        nodes, specified as an integer.
        Window and polynomial order are nonnegative integers. A zero window
        disables smoothing, otherwise the order must be below the window.
        Smoothing is opt-in and affects only the returned card. Screen
        the recovered load for compression before filtering.
        """
        self.results = AnalysisResults()
        card = self.ctx.surface_card
        u_surf = validate.finite_values("position", card.position)
        f_surf = validate.finite_values("load", card.load)
        if u_surf.ndim != 1 or u_surf.size < 3 or u_surf.shape != f_surf.shape:
            raise ValueError("Surface card requires at least three paired samples")

        # A repeated endpoint is a display convention, not another time step.
        closed = u_surf[0] == u_surf[-1] and f_surf[0] == f_surf[-1]
        if closed:
            u_surf, f_surf = u_surf[:-1], f_surf[:-1]
        Nt = len(u_surf)

        spm = validate.positive("spm", self.ctx.spm)
        validate.non_negative("fluid_density", self.ctx.fluid_density)
        for section in self.ctx.rod_string:
            for field in (
                "length", "diameter", "modulus_of_elasticity", "density", "weight_per_foot"
            ):
                validate.positive(field, getattr(section, field))
            validate.non_negative("damping_factor", section.damping_factor)
        L_rod = validate.positive("rod_length", self.ctx.rod_length) * 12.0
        nodes = validate.positive("num_nodes", self.num_nodes)
        if not nodes.is_integer() or nodes < 2:
            raise ValueError("num_nodes must be an integer of at least two")
        Nx = int(nodes)
        window = validate.non_negative("savgol_window", self.savgol_window)
        order = validate.non_negative("savgol_polyorder", self.savgol_polyorder)
        if not window.is_integer() or not order.is_integer() or (window and order >= window):
            raise ValueError("Require integer savgol_polyorder below integer savgol_window")

        # Build rod property arrays at each spatial node
        x = np.linspace(0, L_rod, Nx)
        dx = x[1] - x[0]

        # Time discretization
        T = 60.0 / spm  # Period in seconds
        dt = T / Nt

        # Build material property matrices (Nx,)
        E, A, rho, _ = self._build_rod_properties(x)
        stiffness = E * A

        # Remove the exact submerged weight of each section once at the
        # surface. The recurrence then propagates only the dynamic load.
        buoyant_weight_total = self.ctx.submerged_rod_weight if self.include_gravity else 0.0

        # Initialize solution matrix u(x, t)
        u = np.zeros((Nx, Nt))

        # Boundary condition at x=0 (surface): u(0,t) = surface card position
        u[0, :] = -u_surf  # Negative because downward is positive

        # Initial condition at x=1: from load equilibrium
        # F = E*A/dx * (u[1] - u[0])
        # u[1] = u[0] + F*dx/(E*A)
        D = f_surf - buoyant_weight_total
        u[1, :] = u[0, :] + D * dx / ((stiffness[0] + stiffness[1]) / 2)

        # Damping coefficients
        if self.fluid_damping is not None:
            rates = validate.non_negative_values("fluid_damping", self.fluid_damping)
            if rates.shape != (2,):
                raise ValueError("fluid_damping requires two rates")
            c_up, c_down = rates
        else:
            c_up = c_down = 0.0

        # Select the stroke from centered surface travel across the cycle seam.
        rising = np.roll(u_surf, -1) > np.roll(u_surf, 1)
        damping = np.where(rising, c_up, c_down)

        # March through space from x=1 to x=Nx-1
        # Periodic neighbours preserve acceleration at phase zero.
        for i in range(1, Nx - 1):
            ea_plus = (stiffness[i + 1] + stiffness[i]) / 2
            ea_minus = (stiffness[i - 1] + stiffness[i]) / 2
            row = u[i]
            forward, backward = np.roll(row, -1), np.roll(row, 1)
            acceleration = (forward - 2 * row + backward) / dt**2
            velocity = (forward - backward) / (2 * dt)
            u[i + 1] = (
                row + (ea_minus / ea_plus) * (row - u[i - 1])
                + rho[i] * A[i] * dx**2 / ea_plus * (acceleration + damping * velocity)
            )

        # Extract downhole position (at x=L)
        U_dh = -u[Nx - 1, :]

        # Recover force with the same interface stiffness as the march.
        F_dh = (stiffness[-1] + stiffness[-2]) / (2 * dx) * (u[-1] - u[-2])

        # A filter can erase a compressive excursion at any cycle length.
        self.results.buckling_detected = bool(np.min(F_dh) < -500)
        if window:
            F_dh = savgol_filter(F_dh, int(window), int(order), mode="wrap")
        if closed:
            U_dh = np.append(U_dh, U_dh[0])
            F_dh = np.append(F_dh, F_dh[0])

        # Normalize position to start at 0
        U_dh = U_dh - np.min(U_dh)

        validate_stroke(u_surf, U_dh, F_dh, "finite_difference")

        # Store results
        self.results.downhole_card = CardData(
            position=U_dh.tolist(),
            load=F_dh.tolist()
        )
        self.results.peak_polished_rod_load = float(np.max(f_surf))
        self.results.minimum_polished_rod_load = float(np.min(f_surf))
        self.results.ctx = self.ctx
        self.results.solver_method = "finite_difference"

        return annotate_results(self.results, self.ctx, "finite_difference")

    def _build_rod_properties(self, x: np.ndarray) -> Tuple[np.ndarray, np.ndarray, np.ndarray, np.ndarray]:
        """
        Build material property arrays at each spatial node.
        Returns (E, A, rho, c) arrays of shape (Nx,).
        """
        Nx = len(x)
        E = np.zeros(Nx)
        A = np.zeros(Nx)
        rho = np.zeros(Nx)
        c = np.zeros(Nx)

        # Calculate taper boundaries
        taper_lengths = [s.length * 12.0 for s in self.ctx.rod_string]  # Convert to inches
        taper_cumsum = np.cumsum(taper_lengths)
        cuts = np.zeros(len(taper_cumsum) + 1)
        cuts[1:] = taper_cumsum

        # Assign properties by taper section
        for i, section in enumerate(self.ctx.rod_string):
            mask = (x >= cuts[i]) & (x <= cuts[i + 1])

            # Calculate area in sq inches
            r = section.diameter / 2.0
            area = np.pi * r ** 2

            E[mask] = section.modulus_of_elasticity
            A[mask] = area
            rho[mask] = section.density / (1728 * 386.088)  # lbf·s²/in⁴
            c[mask] = section.damping_factor

        return E, A, rho, c

    def detect_buckling(self) -> bool:
        """Return the latest solve's unfiltered compression verdict."""
        return self.results.buckling_detected


def solve_wave_equation_fd(context: DynacardAnalysisContext) -> AnalysisResults:
    """
    Utility function to run finite difference solver.
    """
    solver = FiniteDifferenceSolver(context)
    return solver.solve()
