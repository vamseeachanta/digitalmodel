"""
ABOUTME: Elastic buckling (linear stability) analysis solver
ABOUTME: Solves eigenvalue problem for critical loads and mode shapes
"""

import numpy as np
from scipy.linalg import eigh, qr, solve_triangular
from typing import Dict, Any, List, Tuple
import logging

from digitalmodel.common import validate

from ..base import StructuralSolver

logger = logging.getLogger(__name__)


class ElasticBucklingSolver(StructuralSolver):
    """
    Linear elastic buckling analysis solver.

    Performs linear stability analysis to determine:
    - Critical buckling loads
    - Mode shapes
    - Buckling factors (ratios to applied load)

    Theory:
    - Eigenvalue problem: (K + λ*Kg)*φ = 0
    - K: Linear elastic stiffness matrix
    - Kg: Geometric stiffness matrix (load-dependent)
    - λ: Buckling factor (critical load ratio)
    - φ: Mode shape (buckling pattern)
    """

    def __init__(self, name: str = "ElasticBucklingSolver", version: str = "1.0.0"):
        """
        Initialize elastic buckling solver.

        Args:
            name: Solver name
            version: Solver version
        """
        super().__init__(name=name, version=version)
        self.num_modes = 5  # Number of buckling modes to extract
        self.eigenvalues = np.array([])
        self.eigenvectors = np.array([])
        self.critical_loads = {}
        self.mode_shapes = {}

    def set_num_modes(self, num_modes: int) -> None:
        """
        Set number of buckling modes to extract.

        Args:
            num_modes: Number of modes (1-100)

        Raises:
            ValueError: If num_modes is invalid
        """
        if not isinstance(num_modes, int) or num_modes < 1 or num_modes > 100:
            raise ValueError(f"num_modes must be int between 1 and 100, got {num_modes}")

        self.num_modes = num_modes
        logger.info("Number of buckling modes set to %d", num_modes)

    def validate_inputs(self) -> Tuple[bool, List[str]]:
        """
        Validate input data for buckling analysis.

        Returns:
            Tuple of (is_valid, error_list)
        """
        errors = []

        # Check elements
        if len(self.elements) == 0:
            errors.append("No elements defined")

        # Check nodes
        if len(self.nodes) == 0:
            errors.append("No nodes defined")

        # Check boundary conditions
        if len(self.boundary_conditions) == 0:
            errors.append("No boundary conditions applied")

        # Check loads (for geometric stiffness)
        if len(self.loads) == 0:
            errors.append("No loads applied (needed for geometric stiffness)")

        # Check material properties
        if 'E' not in self.material_properties or self.material_properties['E'] <= 0:
            errors.append("Invalid Young's modulus")

        # Check num_modes
        if self.num_modes < 1:
            errors.append("num_modes must be >= 1")

        logger.debug("Validation errors: %d", len(errors))
        return len(errors) == 0, errors

    def solve(self) -> Dict[str, Any]:
        """
        Solve a straight beam with finite real stiffness matrices and
        supports that restrain translation and rotation on each component.

        Returns:
            Dictionary with buckling analysis results including:
            - status: "completed" or "failed"
            - critical_loads: Buckling factors for each mode
            - mode_shapes: Eigenvectors (buckling patterns)
            - eigenvalues: λ values for each mode
            - first_critical_load: Lowest buckling factor
        """
        logger.info("Starting elastic buckling analysis")

        # Validate inputs
        is_valid, errors = self.validate_inputs()
        if not is_valid:
            logger.error("Validation failed: %s", errors)
            raise ValueError(f"Input validation failed: {errors}")

        try:
            # Assemble matrices
            logger.info("Assembling stiffness matrix")
            K = self.assemble_global_matrix()

            logger.info("Assembling geometric stiffness matrix")
            Kg = self._assemble_geometric_stiffness_matrix()

            # Apply boundary conditions
            logger.info("Applying boundary conditions")
            K_mod, Kg_mod, basis = self._reduce_buckling_matrices(K, Kg)
            factor = self._stiffness_factor(K.shape[0]) @ basis

            # Solve eigenvalue problem
            logger.info("Solving eigenvalue problem: (K - λKg)φ = 0")
            eigenvalues, eigenvectors = self._solve_eigenvalue_problem(
                K_mod, Kg_mod, factor=factor
            )
            eigenvectors = basis @ eigenvectors
            eigenvectors /= np.linalg.norm(eigenvectors, axis=0)

            # Store results
            self._store_results(eigenvalues, eigenvectors)

            logger.info(
                "Buckling analysis completed - First critical load factor: %.3f",
                self.critical_loads[0] if len(self.critical_loads) > 0 else 0
            )

            return {
                'status': 'completed',
                'critical_loads': self.critical_loads,
                'mode_shapes': self.mode_shapes,
                'eigenvalues': self.eigenvalues.tolist(),
                'first_critical_load': self.critical_loads[0] if len(self.critical_loads) > 0 else 0,
                'num_modes': len(self.critical_loads),
                'num_elements': len(self.elements),
                'num_nodes': len(self.nodes)
            }

        except Exception as e:
            logger.error("Buckling analysis failed: %s", str(e))
            return {
                'status': 'failed',
                'error': str(e)
            }

    def _assemble_geometric_stiffness_matrix(self) -> np.ndarray:
        """
        Assemble geometric stiffness matrix from element axial forces.

        The geometric stiffness matrix accounts for the stiffening or
        destabilizing effects of applied loads on structural rigidity.

        For a beam element with axial force N:
        Kg = (N/L) * geometry_matrix

        Returns:
            Global geometric stiffness matrix (n_dof × n_dof)
        """
        n_nodes = len(self.nodes)
        n_dof = n_nodes * 2
        Kg = np.zeros((n_dof, n_dof))

        logger.debug("Assembling geometric stiffness matrix from %d elements", len(self.elements))

        for elem_id, element in enumerate(self.elements):
            # Estimate element axial force from loads
            # Simple approach: assume load distribution proportional to element
            # In production, would compute from preliminary linear analysis
            N_elem = self._estimate_element_axial_force(elem_id, element)

            if abs(N_elem) > 1e-12:
                # Compute element geometric stiffness
                Kg_elem = self._compute_element_geometric_stiffness(element, N_elem)

                # Add to global matrix
                dof_indices = element.get_global_dof_indices()
                for i, dof_i in enumerate(dof_indices):
                    for j, dof_j in enumerate(dof_indices):
                        if 0 <= dof_i < n_dof and 0 <= dof_j < n_dof:
                            Kg[dof_i, dof_j] += Kg_elem[i, j]

        logger.debug("Geometric stiffness matrix assembled")
        return Kg

    def _estimate_element_axial_force(self, elem_id: int, element: Any) -> float:
        """
        Estimate axial force in element from applied loads.

        For simplicity, assumes uniform load distribution.
        Production code would compute from preliminary linear analysis.

        Args:
            elem_id: Element ID
            element: Element object

        Returns:
            Estimated axial force (N)
        """
        if hasattr(element, "axial_force"):
            return float(element.axial_force)

        # Compute total load magnitude
        total_load = sum(abs(load['magnitude']) for load in self.loads)

        # Distribute proportionally to elements
        num_elements = len(self.elements)
        if num_elements > 0:
            return total_load / num_elements * np.cos(element.angle)
        else:
            return 0.0

    def _compute_element_geometric_stiffness(
        self,
        element: Any,
        axial_force: float
    ) -> np.ndarray:
        """
        Compute element geometric stiffness matrix.

        For a Euler-Bernoulli beam-column element with transverse displacement
        and rotation DOFs, positive axial_force is compressive reference load:

        Kg = N/(30L) * [ 36,   3L, -36,   3L]
                      [ 3L, 4L², -3L,  -L²]
                      [-36,  -3L,  36,  -3L]
                      [ 3L, -L², -3L, 4L²]

        Args:
            element: Element object
            axial_force: Axial force in element (N)

        Returns:
            4×4 element geometric stiffness matrix
        """
        L = element.L
        L2 = L * L

        kg = (axial_force / (30.0 * L)) * np.array([
            [36.0, 3.0 * L, -36.0, 3.0 * L],
            [3.0 * L, 4.0 * L2, -3.0 * L, -L2],
            [-36.0, -3.0 * L, 36.0, -3.0 * L],
            [3.0 * L, -L2, -3.0 * L, 4.0 * L2],
        ])

        return kg

    def _reduce_buckling_matrices(
        self, K: np.ndarray, Kg: np.ndarray
    ) -> Tuple[np.ndarray, np.ndarray, np.ndarray]:
        """
        Return the reduced matrix pair and the map back to nodal DOFs.

        K and Kg are equally sized finite real square matrices with one
        displacement and one rotation per node on a straight beam.
        Constrained DOFs must be removed rather than identity-stamped into both
        matrices; otherwise fixed DOFs create artificial eigenvalues of 1.0.
        """
        from scipy.sparse.csgraph import connected_components

        K = validate.finite_values("K", K)
        Kg = validate.finite_values("Kg", Kg)
        if K.ndim != 2 or K.shape[0] != K.shape[1] or Kg.shape != K.shape:
            raise ValueError("K and Kg must be square matrices of the same size")
        n_dof = K.shape[0]
        constrained = self.constrained_dof_indices(self.boundary_conditions, n_dof)
        free_dofs = [index for index in range(n_dof) if index not in constrained]
        if not free_dofs:
            raise ValueError("All DOFs are constrained; buckling eigenproblem is empty")

        # Each connected straight beam has two rigid motions, v(x) = a + b*x.
        # A pin fixes v at one x. A second distinct pin or any fixed rotation
        # removes the remaining slope, independently of mesh conditioning.
        adjacency = K[::2, ::2] != 0
        count, labels = connected_components(adjacency, directed=False)
        for component in range(count):
            nodes = np.flatnonzero(labels == component)
            pins = [i for i in nodes if 2 * i in constrained]
            positions = {validate.finite("node x", self.nodes[i][0]) for i in pins}
            rotation_fixed = any(2 * i + 1 in constrained for i in nodes)
            if not pins or (len(positions) == 1 and not rotation_fixed):
                raise ValueError("Singular elastic stiffness: unrestrained rigid-body motion")

        basis = np.eye(n_dof)[:, free_dofs]
        selector = np.ix_(free_dofs, free_dofs)
        return K[selector], Kg[selector], basis

    def _stiffness_factor(self, n_dof: int) -> np.ndarray:
        """Return M with M.T @ M equal to the assembled elastic stiffness.

        Each element has positive finite E, I and L. Its stiffness is
        (EI/L) [[4, 2], [2, 4]] on the end rotations relative to the chord,
        theta - (v2 - v1)/L, which is exact for the Hermite beam element.
        Building K from these rows keeps a short element's large stiffness
        out of its neighbours' entries, so no cancellation occurs.
        """
        chord = np.array([[2.0, 1.0], [0.0, np.sqrt(3.0)]])  # chord.T @ chord = [[4, 2], [2, 4]]
        rows = np.zeros((2 * len(self.elements), n_dof))
        for k, element in enumerate(self.elements):
            length = validate.positive("element L", element.L)
            stiffness = validate.positive("element E*I", element.E * element.I) / length
            relative = np.array([[1 / length, 1.0, -1 / length, 0.0],
                                 [1 / length, 0.0, -1 / length, 1.0]])
            local = np.sqrt(stiffness) * chord @ relative @ element.compute_transformation_matrix()
            rows[2 * k:2 * k + 2, element.get_global_dof_indices()] += local
        return rows

    @classmethod
    def constrained_dof_indices(cls, supports: Dict[str, Any], n_dof: int) -> set[int]:
        """Resolve fixed nodes, pins and named restraints on a two-DOF beam.

        The DOF count is positive and even. Node IDs are zero-based integers
        within the model. Repeated restraints constrain the same DOF once.
        """
        count = validate.positive("n_dof", n_dof)
        if count % 2:
            raise ValueError("n_dof must be even")
        restraints = [
            (node, ("y", "theta")) for node in supports.get("fixed_nodes", [])
        ]
        restraints.extend((node, ("y",)) for node in supports.get("pinned_nodes", []))
        restraints.extend((item["node"], item["dofs"]) for item in supports.get("fixed_dofs", []))

        constrained: set[int] = set()
        for node, dofs in restraints:
            index = validate.in_range("support node", node, 0, count / 2 - 1)
            if not index.is_integer():
                raise ValueError("support node must be an integer")
            if not isinstance(dofs, (list, tuple)) or not dofs:
                raise ValueError("support dofs must be a non-empty sequence of names")
            for name in dofs:
                constrained.add(2 * int(index) + cls._dof_offset(name))
        return constrained

    @staticmethod
    def _dof_offset(dof_name: str) -> int:
        """Map a transverse displacement or rotation name to its beam DOF."""
        if not isinstance(dof_name, str):
            raise TypeError("beam DOF name must be text")
        normalized = dof_name.lower()
        if normalized in {"y", "uy", "translation", "transverse"}:
            return 0
        if normalized in {"theta", "rotation", "rz"}:
            return 1
        raise ValueError(f"Unsupported beam DOF name for buckling BC: {dof_name}")

    def _solve_eigenvalue_problem(
        self,
        K: np.ndarray,
        Kg: np.ndarray,
        factor: np.ndarray | None = None,
    ) -> Tuple[np.ndarray, np.ndarray]:
        """
        Solve eigenvalue problem (K - λKg)φ = 0.

        K and Kg must be nonempty, equally sized symmetric square matrices of
        finite real entries; symmetry is tested relative to the largest entry.
        K must be positive definite. An optional factor M, with as many
        columns as K and M.T @ M = K, replaces K in the solve.

        Returns:
            Tuple of (eigenvalues, eigenvectors)

        Raises:
            ValueError: If eigenvalue solution fails
        """

        K = validate.finite_values("K", K)
        Kg = validate.finite_values("Kg", Kg)
        if K.ndim != 2 or not K.size or K.shape[0] != K.shape[1] or Kg.shape != K.shape:
            raise ValueError("K and Kg must be nonempty square matrices of the same size")
        for name, matrix in (("elastic stiffness", K), ("geometric stiffness", Kg)):
            if not np.allclose(matrix, matrix.T, rtol=0, atol=1e-12 * np.abs(matrix).max()):
                raise ValueError(f"The {name} must be symmetric")

        singular = "Singular elastic stiffness: check supports for rigid-body modes"
        n = K.shape[0]
        if factor is None:
            # Factor K after unit-diagonal scaling; a failed Cholesky means K
            # is not positive definite.
            diagonal = K.diagonal()
            if np.any(diagonal <= 0):
                raise ValueError(singular)
            scale = np.sqrt(diagonal)
            try:
                lower = np.linalg.cholesky(K / scale[:, None] / scale[None, :])
            except np.linalg.LinAlgError as exc:
                raise ValueError(singular) from exc
            factor = lower.T * scale[None, :]
        factor = validate.finite_values("factor", factor)
        if factor.ndim != 2 or factor.shape[1] != n:
            raise ValueError("The stiffness factor must have one column per DOF")

        # With M P = Q R, K = P R^T R P^T. For y = R P^T phi the pair becomes
        # the symmetric problem C y = (1/λ) y with C = R^-T P^T Kg P R^-1.
        # Rows are sorted by norm so Householder QR stays accurate when
        # element stiffnesses differ by many orders of magnitude.
        order = np.argsort(-np.linalg.norm(factor, axis=1), kind="stable")
        R, pivots = qr(factor[order], mode="r", pivoting=True)
        R = R[:n]
        pivot_diagonal = np.abs(np.diagonal(R))
        if R.shape[0] < n or pivot_diagonal[-1] <= n * np.finfo(float).eps * pivot_diagonal[0]:
            raise ValueError(singular)
        inverse = solve_triangular(R, np.eye(n))
        C = inverse.T @ Kg[np.ix_(pivots, pivots)] @ inverse
        inverse_loads, modes = eigh((C + C.T) / 2)

        # 1/λ within round-off of zero belongs to a direction that Kg does not load.
        keep = inverse_loads > n * np.finfo(float).eps * np.abs(inverse_loads).max()
        eigenvalues = 1.0 / inverse_loads[keep]
        eigenvectors = np.zeros((n, int(keep.sum())))
        eigenvectors[pivots] = inverse @ modes[:, keep]

        sort_indices = np.argsort(eigenvalues)
        n_modes = min(self.num_modes, len(eigenvalues))
        eigenvalues = eigenvalues[sort_indices][:n_modes]
        eigenvectors = eigenvectors[:, sort_indices][:, :n_modes]
        if len(eigenvalues) == 0:
            raise ValueError("No finite positive buckling eigenvalues found")
        logger.debug("Eigenvalue problem solved - %d modes found", len(eigenvalues))
        return eigenvalues, eigenvectors

    def _store_results(self, eigenvalues: np.ndarray, eigenvectors: np.ndarray) -> None:
        """
        Store buckling analysis results.

        Args:
            eigenvalues: Critical load factors (λ)
            eigenvectors: Mode shapes (φ)
        """
        self.eigenvalues = eigenvalues
        self.eigenvectors = eigenvectors
        self.critical_loads = {}
        self.mode_shapes = {}

        for mode_id, (eigenvalue, eigenvector) in enumerate(zip(eigenvalues, eigenvectors.T)):
            self.critical_loads[mode_id] = float(eigenvalue)
            self.mode_shapes[mode_id] = eigenvector.astype(float)

        logger.debug("Results stored for %d buckling modes", len(self.critical_loads))

    def get_solver_metadata(self) -> Dict[str, Any]:
        """
        Get solver metadata.

        Returns:
            Dictionary with solver information
        """
        return {
            'name': self.name,
            'version': self.version,
            'type': 'structural',
            'analysis_type': 'linear_buckling',
            'solver_name': 'Elastic Buckling Analysis',
            'theory': 'Eigenvalue analysis of (K - λKg)φ = 0',
            'dof_per_node': 2,
            'dimension': 2
        }

    def get_results_summary(self) -> Dict[str, Any]:
        """
        Get summary of buckling analysis results.

        Returns:
            Dictionary with key results
        """
        if len(self.critical_loads) == 0:
            return {'status': 'not_solved'}

        return {
            'status': 'completed',
            'num_modes': len(self.critical_loads),
            'first_critical_load': self.critical_loads[0],
            'critical_loads': self.critical_loads,
            'num_elements': len(self.elements),
            'num_nodes': len(self.nodes)
        }

    def get_mode_shape(self, mode_id: int) -> np.ndarray:
        """
        Get mode shape for specified buckling mode.

        Args:
            mode_id: Mode number (0-indexed)

        Returns:
            Mode shape vector

        Raises:
            IndexError: If mode_id is out of range
        """
        if mode_id not in self.mode_shapes:
            raise IndexError(f"Mode {mode_id} not found")

        return self.mode_shapes[mode_id]
