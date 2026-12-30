# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# ABOUTME: Finite difference solver for the sucker rod wave equation.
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
    Finite difference solver for the sucker rod wave equation.
    Ported from the legacy implementation in an operator's well-management system.

    For one undamped section, march in space for each sampled harmonic.
    Aliased frequencies and peaks between samples remain unresolved.
    Other cases retain the legacy time stencil.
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
        self.savgol_window: Optional[int] = None
        self.savgol_polyorder: int = 5

    def solve(self) -> AnalysisResults:
        """
        Return downhole position and load. A single undamped rod returns
        raw loads unless a smoothing window is set. The legacy default
        for tapered or damped rods remains 21 samples.
        """
        self.results = AnalysisResults()
        u_surf = np.array(self.ctx.surface_card.position)
        f_surf = np.array(self.ctx.surface_card.load)
        uniform = (
            len(self.ctx.rod_string) == 1
            and self.ctx.rod_string[0].damping_factor == 0
            and (self.fluid_damping is None or tuple(self.fluid_damping) == (0, 0))
        )
        if uniform:
            U_dh, F_dh = self._uniform_card(u_surf, f_surf)
        else:
            U_dh, F_dh = self._legacy_card(u_surf, f_surf)
            self.results.buckling_detected = bool(np.min(F_dh) < -500)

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

    def _uniform_card(self, position, load):
        """Undamped bar with equally spaced samples over one period.

        Fourier differentiation in time avoids attenuating resolved harmonics
        in the acceleration stencil. Finite differences remain centered in
        space, including the half-cell inertia at each force boundary.
        """
        validate_stroke(position, position, load, "finite_difference")
        closed = position[0] == position[-1] and load[0] == load[-1]
        if closed:
            position, load = position[:-1], load[:-1]
            validate_stroke(position, position, load, "finite_difference")

        rod = self.ctx.rod_string[0]
        spm = validate.positive("spm", self.ctx.spm)
        for field in ("modulus_of_elasticity", "density", "diameter", "length", "weight_per_foot"):
            validate.positive(field, getattr(rod, field))
        area = np.pi * rod.diameter**2 / 4
        ea = rod.modulus_of_elasticity * area
        if self.include_gravity:
            density = validate.non_negative("fluid_density", self.ctx.fluid_density)
            displaced = density * area * rod.length / 144
            load = load - (self.ctx.rod_weight - displaced)

        # u_xx = -k²u for each harmonic, with u positive down and F = EA u_x.
        # Convert lb/ft³ to lbf s²/in⁴ before calculating wave speed.
        speed = np.sqrt(rod.modulus_of_elasticity * 1728 * 386.088 / rod.density)
        omega = 2 * np.pi * np.fft.rfftfreq(len(load), d=60 / spm / len(load))
        nodes = validate.positive("num_nodes", self.num_nodes)
        if nodes < 2 or not nodes.is_integer():
            raise ValueError("num_nodes must be an integer of at least two")
        dx = rod.length * 12 / (nodes - 1)
        # Centered spatial recurrence is oscillatory only for k dx < 2.
        coefficient = 1 - 0.5 * (omega * dx / speed)**2
        if coefficient[-1] <= -1:
            raise ValueError("Increase num_nodes to resolve the highest frequency")
        previous = -np.fft.rfft(position)
        current = coefficient * previous + np.fft.rfft(load) * dx / ea
        for _ in range(2, int(nodes)):
            previous, current = current, 2 * coefficient * current - previous
        travel = -np.fft.irfft(current, n=len(load))
        force = np.fft.irfft((coefficient * current - previous) * ea / dx, n=len(load))

        self.results.buckling_detected = bool(np.min(force) < -500)
        if self.savgol_window:
            force = savgol_filter(force, self.savgol_window, self.savgol_polyorder, mode="wrap")
        if closed:
            return np.append(travel, travel[0]), np.append(force, force[0])
        return travel, force

    def _legacy_card(self, u_surf, f_surf):
        Nt = len(u_surf)

        # Rod string properties
        L_rod = self.ctx.rod_length * 12.0  # Convert feet to inches
        Nx = self.num_nodes

        # Build rod property arrays at each spatial node
        x = np.linspace(0, L_rod, Nx)
        dx = x[1] - x[0]

        # Time discretization
        T = 60.0 / self.ctx.spm  # Period in seconds
        t = np.linspace(0, T, Nt)
        dt = t[1] - t[0]

        # Build material property matrices (Nx,)
        E, A, rho, c = self._build_rod_properties(x)

        # Wave speed at each node
        a = np.sqrt(E / rho)

        # Buoyant weight calculation
        rho_fluid = self.ctx.fluid_density  # lbs/ft^3
        rho_steel = 490.0  # lbs/ft^3
        buoyancy_factor = 1.0 - rho_fluid / rho_steel

        # Calculate buoyant weight distribution
        dV = dx * A  # Volume per segment (in^3)
        dW = rho * dV / (12.0 ** 3)  # Weight per segment (lbs)
        buoyant_weight_total = np.sum(dW) * buoyancy_factor * 32.174  # in lbf

        # Initialize solution matrix u(x, t)
        u = np.zeros((Nx, Nt))

        # Boundary condition at x=0 (surface): u(0,t) = surface card position
        u[0, :] = -u_surf  # Negative because downward is positive

        # Initial condition at x=1: from load equilibrium
        # F = E*A/dx * (u[1] - u[0])
        # u[1] = u[0] + F*dx/(E*A)
        D = f_surf - buoyant_weight_total if self.include_gravity else f_surf
        u[1, :] = u[0, :] + D * dx / (E[0] * A[0])

        # Damping coefficients
        if self.fluid_damping is not None:
            c_up, c_down = self.fluid_damping
        else:
            c_up = c_down = 0.0

        # Find upstroke/downstroke transition
        up_dn_idx = int(np.mean(np.where(u_surf == np.min(u_surf))[0]))

        # March through space from x=1 to x=Nx-1
        g = 32.174 * 12.0  # gravity in in/s^2

        for i in range(1, Nx - 1):
            for j in range(1, Nt - 1):
                # Material properties at this node
                E_plus = (E[i + 1] * A[i + 1] + E[i] * A[i]) / 2.0
                E_mins = (E[i - 1] * A[i - 1] + E[i] * A[i]) / 2.0
                rhoA = rho[i] * A[i]

                # Damping (direction-dependent)
                c_val = c_up if j < up_dn_idx else c_down
                rhoAc = rhoA * c_val

                # Velocity sign for friction
                if (u[i, j + 1] - u[i, j]) > 0:
                    sign = 1
                elif (u[i, j + 1] - u[i, j]) < 0:
                    sign = -1
                else:
                    sign = 0

                # Finite difference coefficients
                C1 = (rhoA / E_plus) * (dx / dt) ** 2
                C2 = (rhoAc / E_plus) * (dx ** 2) / dt

                # Explicit update formula
                u[i + 1, j] = (
                    u[i, j]
                    + (E_mins / E_plus) * u[i, j]
                    - (E_mins / E_plus) * u[i - 1, j]
                    + C1 * (u[i, j + 1] - 2 * u[i, j] + u[i, j - 1])
                    + C2 * (u[i, j + 1] - u[i, j - 1]) / 2.0
                )

            # Handle ghost points (periodic boundary in time)
            u[i + 1, 0] = u[i + 1, 1]
            u[i + 1, Nt - 1] = u[i + 1, 0]

        # Extract downhole position (at x=L)
        U_dh = -u[Nx - 1, :]

        # Calculate downhole load using stress-strain relation
        # F = E*A/dx * (u[Nx-1] - u[Nx-2]) + buoyant weight
        F_dh = np.zeros(Nt)
        for j in range(Nt):
            F_dh[j] = (E[Nx - 1] * A[Nx - 1] / dx) * (u[Nx - 1, j] - u[Nx - 2, j])

        # Add buoyant weight distribution
        buoyant_at_pump = buoyant_weight_total
        F_dh = F_dh + buoyant_at_pump

        # Preserve the original smoothing default for tapered or damped rods.
        window = 21 if self.savgol_window is None else self.savgol_window
        if window > 0 and Nt > window:
            F_dh = savgol_filter(F_dh, window, self.savgol_polyorder)

        F_dh[Nt - 1] = F_dh[0]
        U_dh[Nt - 1] = U_dh[0]
        return U_dh, F_dh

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
            rho[mask] = section.density / (12.0 ** 3)  # Convert lbs/ft^3 to lbs/in^3
            c[mask] = section.damping_factor

        return E, A, rho, c

    def detect_buckling(self) -> bool:
        """Return the latest compression screen, independent of display filtering on uniform rods."""
        return self.results.buckling_detected


def solve_wave_equation_fd(context: DynacardAnalysisContext) -> AnalysisResults:
    """
    Utility function to run finite difference solver.
    """
    solver = FiniteDifferenceSolver(context)
    return solver.solve()
