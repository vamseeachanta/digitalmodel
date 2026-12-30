# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

# ABOUTME: Finite difference solver for the sucker rod wave equation.
# ABOUTME: Provides comparison against Gibbs analytical solver for validation.

import numpy as np
from scipy.signal import savgol_filter
from typing import Optional, Tuple
from digitalmodel.common import validate
from .exceptions import PhysicsError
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
        Return downhole position and load for paired finite real measurements
        (inches and lbf). Section damping and the optional up/down damping pair
        must be finite and nonnegative. A single undamped rod uses one uniformly
        sampled cycle. Damped or tapered rods retain the legacy 21-point filter.
        """
        self.results = AnalysisResults()
        u_surf = self.ctx.surface_card.position
        f_surf = self.ctx.surface_card.load
        damping = [
            validate.non_negative("damping_factor", rod.damping_factor)
            for rod in self.ctx.rod_string
        ]
        fluid = self.fluid_damping
        if fluid is not None:
            fluid = validate.non_negative_values("fluid_damping", fluid)
            if fluid.shape != (2,):
                raise ValueError("fluid_damping needs an upstroke and a downstroke value")
        uniform = (
            len(damping) == 1 and damping[0] == 0
            and (fluid is None or not fluid.any())
        )
        if uniform:
            U_dh, F_dh = self._uniform_card(u_surf, f_surf)
        else:
            u_surf = validate.finite_values("position", u_surf)
            f_surf = validate.finite_values("load", f_surf)
            validate_stroke(u_surf, u_surf, f_surf, "finite_difference")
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
        """March one undamped bar over at least three paired finite samples.

        Position (in) and load (lbf) are equal-length, one-dimensional
        arrays spanning one uniformly sampled period. With fd_sampling set
        to endpoint_exclusive (default), every pair is a distinct phase.
        With endpoint_inclusive, the final pair repeats the first phase.
        At least three pairs must remain after excluding that endpoint.
        Stroke rate, rod properties and dry line weight must be positive,
        fluid density nonnegative and node count integral and at least two.
        A nonzero filter window and its smaller polynomial order must be
        nonnegative integers. None or zero disables the window.
        """
        position = validate.finite_values("position", position)
        load = validate.finite_values("load", load)
        validate_stroke(position, position, load, "finite_difference")
        # Equal measurements can occur at distinct phases. Only the
        # acquisition convention tells us whether the final phase repeats.
        sampling = self.ctx.calc_params.fd_sampling
        if not isinstance(sampling, str) or sampling not in (
            "endpoint_exclusive", "endpoint_inclusive"
        ):
            raise ValueError("fd_sampling must be endpoint_exclusive or endpoint_inclusive")
        closed = sampling == "endpoint_inclusive"
        if closed:
            position, load = position[:-1], load[:-1]
            validate_stroke(position, position, load, "finite_difference")

        rod = self.ctx.rod_string[0]
        spm = validate.positive("spm", self.ctx.spm)
        modulus = validate.positive("modulus_of_elasticity", rod.modulus_of_elasticity)
        density = validate.positive("density", rod.density)
        diameter = validate.positive("diameter", rod.diameter)
        length = validate.positive("length", rod.length)
        weight = validate.positive("weight_per_foot", rod.weight_per_foot)
        fluid_density = validate.non_negative("fluid_density", self.ctx.fluid_density)
        area = np.pi * diameter**2 / 4
        ea = modulus * area
        if self.include_gravity:
            load = load - length * (weight - fluid_density * area / 144)

        nodes = validate.positive("num_nodes", self.num_nodes)
        if not nodes.is_integer():
            raise ValueError("num_nodes must be an integer")
        if nodes < 2:
            raise PhysicsError("num_nodes must be at least two", solver="finite_difference")
        dx = length * 12 / (nodes - 1)
        # Bower, Applied Mechanics of Solids §4.3.3. Convert lb/ft³ to
        # lbf s²/in⁴ for c² = E/rho. Keep the supported grid range k dx < 2.
        speed = np.sqrt(modulus * 1728 * 386.088 / density)
        omega = 2 * np.pi * np.fft.rfftfreq(len(load), d=60 / spm / len(load))
        k = omega / speed
        phase = k * dx
        if phase[-1] >= 2:
            raise PhysicsError(
                "Increase num_nodes to resolve the highest frequency",
                solver="finite_difference",
                details={"num_nodes": int(nodes), "max_k_dx": float(phase[-1])},
            )

        # Fit the centered differences to u'' = -k²u and F = EA u'.
        # Splitting the force update across the two ends of a cell gives
        # u[j+1] + u[j-1] = 2 cos(phase) u[j], since
        # sin(phase) tan(phase/2) = 1 - cos(phase). The DC limits are
        # zero force change and compliance dx/EA. March force explicitly
        # to avoid subtracting nearly equal displacements on fine grids.
        half_stiffness = ea * k * np.tan(phase / 2)
        compliance = dx * np.sinc(phase / np.pi) / ea
        u = -np.fft.rfft(position)
        f = np.fft.rfft(load)
        for _ in range(int(nodes) - 1):
            f -= half_stiffness * u
            u += compliance * f
            f -= half_stiffness * u
        travel = -np.fft.irfft(u, n=len(load))
        force = np.fft.irfft(f, n=len(load))

        buckling = bool(np.min(force) < -500)
        if self.savgol_window is not None:
            window = validate.non_negative("savgol_window", self.savgol_window)
            order = validate.non_negative("savgol_polyorder", self.savgol_polyorder)
            if not window.is_integer() or not order.is_integer() or (window and order >= window):
                raise ValueError("savgol_window and savgol_polyorder need integers with order < window")
            if window:
                force = savgol_filter(force, int(window), int(order), mode="wrap")
        self.results.buckling_detected = buckling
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
