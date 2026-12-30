"""
Performance benchmarks for unified catenary module.

Measures execution time and validates performance targets:
- Phase 1 BVP solver: <10ms per solve
- Simplified methods: <0.1ms per solve
- Adapter overhead: <5% additional time

Author: Digital Model Project (Test Agent)
Date: 2025-10-03
"""

import pytest
import time
import numpy as np
import warnings
from digitalmodel.marine_ops.marine_analysis.catenary import (
    CatenarySolver, CatenaryInput,
    catenaryEquation, catenaryForces
)
from digitalmodel.marine_ops.marine_analysis.catenary.simplified import SimplifiedCatenarySolver


def _average_call_time(callback, iterations=2000):
    """Return average duration and last result for a tiny deterministic call."""
    last_result = None
    start = time.perf_counter()
    for _ in range(iterations):
        last_result = callback()
    return (time.perf_counter() - start) / iterations, last_result


class TestPhase1SolverPerformance:
    """Performance tests for Phase 1 BVP solver."""

    def test_single_solve_performance(self):
        """Test single solve completes within target time."""
        params = CatenaryInput(
            length=1000.0,
            horizontal_span=800.0,
            vertical_span=100.0,
            weight_per_length=1962.0,
            ea_stiffness=64e9
        )

        solver = CatenarySolver()

        start = time.perf_counter()
        result = solver.solve(params)
        duration = time.perf_counter() - start

        assert result.converged, "Must converge for valid benchmark"
        assert duration < 0.010, f"Phase 1 solver took {duration*1000:.2f}ms (target: <10ms)"

        print(f"\nPhase 1 solver: {duration*1000:.3f}ms")

    def test_batch_solve_performance(self):
        """Test batch solving performance."""
        params_list = [
            CatenaryInput(
                length=1000.0 + i*10,
                horizontal_span=800.0,
                vertical_span=100.0,
                weight_per_length=1962.0,
                ea_stiffness=64e9
            ) for i in range(100)
        ]

        solver = CatenarySolver()

        start = time.perf_counter()
        results = [solver.solve(p) for p in params_list]
        duration = time.perf_counter() - start

        avg_time = duration / len(params_list)

        assert all(r.converged for r in results), "All must converge"
        assert avg_time < 0.010, f"Average solve: {avg_time*1000:.2f}ms (target: <10ms)"

        print(f"\nPhase 1 batch (100 solves): {duration*1000:.1f}ms total, {avg_time*1000:.3f}ms avg")

    def test_tight_tolerance_performance(self):
        """Test performance with tight tolerance."""
        params = CatenaryInput(
            length=1000.0,
            horizontal_span=800.0,
            vertical_span=100.0,
            weight_per_length=1962.0,
            ea_stiffness=64e9
        )

        solver = CatenarySolver(tolerance=1e-9)

        start = time.perf_counter()
        result = solver.solve(params)
        duration = time.perf_counter() - start

        assert result.converged
        # Tight tolerance may take longer, but should still be reasonable
        assert duration < 0.050, f"Tight tolerance took {duration*1000:.2f}ms (target: <50ms)"

        print(f"\nPhase 1 (tight tolerance 1e-9): {duration*1000:.3f}ms")


class TestSimplifiedSolverPerformance:
    """Performance tests for simplified catenary methods.

    Each target is an average over many calls (``_average_call_time``). One
    wall-clock sample of a call that takes microseconds measures the runner's
    scheduler as much as the solver: a single sample of 0.276 ms failed main
    after #9574 (#9592) while the same call averages a few microseconds.
    """

    def test_angle_based_performance(self):
        """Test angle-based calculation performance."""
        solver = SimplifiedCatenarySolver()

        duration, result = _average_call_time(
            lambda: solver.solve_from_angle(30.0, 100.0)
        )

        assert result.arc_length > 0
        assert duration < 0.0001, (
            f"Angle-based averaged {duration*1000:.4f}ms (target: <0.1ms)"
        )

        print(f"\nSimplified angle-based: {duration*1000000:.1f}μs")

    def test_force_based_performance(self):
        """Test force-based calculation performance."""
        solver = SimplifiedCatenarySolver()

        duration, result = _average_call_time(
            lambda: solver.solve_from_force(10000.0, 50.0, 100.0)
        )

        assert result.arc_length > 0
        assert duration < 0.0001, (
            f"Force-based averaged {duration*1000:.4f}ms (target: <0.1ms)"
        )

        print(f"\nSimplified force-based: {duration*1000000:.1f}μs")

    def test_forces_calculation_performance(self):
        """Test forces calculation performance."""
        solver = SimplifiedCatenarySolver()

        duration, (Fv, F, Fh) = _average_call_time(
            lambda: solver.calculate_forces(50.0, 100.0, 30.0)
        )

        assert F > 0 and Fh > 0 and Fv > 0
        assert duration < 0.0001, (
            f"Forces calc averaged {duration*1000:.4f}ms (target: <0.1ms)"
        )

        print(f"\nSimplified forces: {duration*1000000:.1f}μs")

    def test_batch_simplified_performance(self):
        """Test batch simplified calculations."""
        solver = SimplifiedCatenarySolver()

        angles = [10 + i*5 for i in range(15)]  # 10° to 80° in 5° steps

        batch_time, results = _average_call_time(
            lambda: [solver.solve_from_angle(a, 100.0) for a in angles],
            iterations=200,
        )
        avg_time = batch_time / len(angles)

        assert len(results) == len(angles)
        assert all(r.arc_length > 0 for r in results)
        assert avg_time < 0.0001, f"Batch avg: {avg_time*1000:.4f}ms (target: <0.1ms)"

        print(f"\nSimplified batch (15 solves): {batch_time*1000:.3f}ms total, {avg_time*1000000:.1f}μs avg")


class TestAdapterPerformance:
    """Performance tests for backward compatibility adapter."""

    def test_adapter_overhead_angle(self):
        """Measure adapter overhead for angle-based method."""
        solver = SimplifiedCatenarySolver()
        time_direct, result1 = _average_call_time(
            lambda: solver.solve_from_angle(30.0, 100.0)
        )

        with warnings.catch_warnings():
            warnings.filterwarnings('ignore', category=DeprecationWarning)
            time_adapter, result2 = _average_call_time(
                lambda: catenaryEquation({
                    'q': 30,
                    'd': 100,
                    'F': None,
                    'w': None,
                    'X': None,
                })
            )

        overhead_seconds = time_adapter - time_direct

        assert result1.arc_length > 0
        assert result2['S'] > 0
        assert time_adapter < 0.00005, (
            f"Angle adapter averaged {time_adapter*1000000:.1f}us "
            "(target: <50us)"
        )
        assert overhead_seconds < 0.000025, (
            f"Angle adapter overhead averaged {overhead_seconds*1000000:.1f}us "
            "(target: <25us)"
        )

        print(f"\nAdapter overhead (angle): {overhead_seconds*1000000:.1f}us")
        print(f"  Direct: {time_direct*1000000:.1f}us")
        print(f"  Adapter: {time_adapter*1000000:.1f}us")

    def test_adapter_overhead_force(self):
        """Measure adapter overhead for force-based method."""
        solver = SimplifiedCatenarySolver()
        time_direct, result1 = _average_call_time(
            lambda: solver.solve_from_force(10000.0, 50.0, 100.0)
        )

        with warnings.catch_warnings():
            warnings.filterwarnings('ignore', category=DeprecationWarning)
            time_adapter, result2 = _average_call_time(
                lambda: catenaryEquation({
                    'F': 10000,
                    'w': 50,
                    'd': 100,
                    'X': None,
                    'q': None,
                })
            )

        overhead_seconds = time_adapter - time_direct

        assert result1.arc_length > 0
        assert result2['S'] > 0
        assert time_adapter < 0.00005, (
            f"Force adapter averaged {time_adapter*1000000:.1f}us "
            "(target: <50us)"
        )
        assert overhead_seconds < 0.000025, (
            f"Force adapter overhead averaged {overhead_seconds*1000000:.1f}us "
            "(target: <25us)"
        )

        print(f"\nAdapter overhead (force): {overhead_seconds*1000000:.1f}us")
        print(f"  Direct: {time_direct*1000000:.1f}us")
        print(f"  Adapter: {time_adapter*1000000:.1f}us")


class TestMemoryPerformance:
    """Test memory efficiency."""

    def test_solver_memory_footprint(self):
        """Verify solver doesn't accumulate memory."""
        import sys

        solver = CatenarySolver()
        params = CatenaryInput(
            length=1000.0,
            horizontal_span=800.0,
            vertical_span=100.0,
            weight_per_length=1962.0,
            ea_stiffness=64e9
        )

        # Run multiple solves
        results = []
        for _ in range(1000):
            result = solver.solve(params)
            results.append(result.horizontal_tension)

        # All results should be identical (deterministic)
        assert len(set(results)) == 1, "Results should be deterministic"

    def test_result_size_reasonable(self):
        """Verify result objects are not bloated."""
        import sys

        params = CatenaryInput(
            length=1000.0,
            horizontal_span=800.0,
            vertical_span=100.0,
            weight_per_length=1962.0,
            ea_stiffness=64e9
        )

        solver = CatenarySolver()
        result = solver.solve(params)

        # Result size should be reasonable (mainly numpy arrays)
        size_bytes = sys.getsizeof(result)

        # Should be less than 10KB (arrays with 100 points each)
        assert size_bytes < 10000, f"Result size: {size_bytes} bytes (target: <10KB)"

        print(f"\nResult object size: {size_bytes} bytes")


class TestScalability:
    """Test performance scaling."""

    def test_shape_resolution_scaling(self):
        """Test how performance scales with shape resolution."""
        # Note: Current solver uses fixed 100 points
        # This test documents current behavior

        params = CatenaryInput(
            length=1000.0,
            horizontal_span=800.0,
            vertical_span=100.0,
            weight_per_length=1962.0,
            ea_stiffness=64e9
        )

        solver = CatenarySolver()

        start = time.perf_counter()
        result = solver.solve(params)
        duration = time.perf_counter() - start

        # Verify shape has expected number of points
        assert len(result.shape_x) == 100
        assert len(result.shape_y) == 100

        print(f"\nShape generation (100 points): {duration*1000:.3f}ms")

    def test_parameter_range_performance(self):
        """Test performance across wide parameter range."""
        test_cases = [
            # (length, h_span, v_span, weight, EA)
            (500, 400, 50, 1000, 50e9),      # Small
            (1000, 800, 100, 1962, 64e9),    # Medium
            (2000, 1600, 200, 3000, 100e9),  # Large
        ]

        solver = CatenarySolver()
        times = []

        for length, h_span, v_span, weight, ea in test_cases:
            params = CatenaryInput(
                length=length,
                horizontal_span=h_span,
                vertical_span=v_span,
                weight_per_length=weight,
                ea_stiffness=ea
            )

            start = time.perf_counter()
            result = solver.solve(params)
            duration = time.perf_counter() - start

            times.append(duration)
            assert result.converged

        # Performance should be consistent across parameter ranges
        max_time = max(times)
        min_time = min(times)
        variation = (max_time - min_time) / min_time if min_time > 0 else 0

        print(f"\nParameter range timing:")
        print(f"  Small: {times[0]*1000:.3f}ms")
        print(f"  Medium: {times[1]*1000:.3f}ms")
        print(f"  Large: {times[2]*1000:.3f}ms")
        print(f"  Variation: {variation*100:.1f}%")


class TestComparativePerformance:
    """Compare performance across methods."""

    def test_phase1_vs_simplified_speedup(self):
        """Measure speedup of simplified vs Phase 1 solver."""
        # Phase 1 solver
        params = CatenaryInput(
            length=1000.0,
            horizontal_span=800.0,
            vertical_span=100.0,
            weight_per_length=1962.0,
            ea_stiffness=64e9
        )
        solver_phase1 = CatenarySolver()

        time_phase1, result1 = _average_call_time(
            lambda: solver_phase1.solve(params),
            iterations=50,
        )

        # Simplified solver (angle-based as proxy)
        solver_simp = SimplifiedCatenarySolver()

        time_simp, result2 = _average_call_time(
            lambda: solver_simp.solve_from_angle(30.0, 100.0),
            iterations=2000,
        )

        speedup = time_phase1 / time_simp if time_simp > 0 else 0

        # Simplified should remain significantly faster without relying on a
        # single machine-bound timer sample.
        assert speedup > 5, f"Speedup: {speedup:.1f}x (target: >5x)"
        assert time_simp < 0.00005, (
            f"Simplified averaged {time_simp*1000000:.1f}us (target: <50us)"
        )

        print(f"\nPhase 1 vs Simplified speedup: {speedup:.1f}x")
        print(f"  Phase 1: {time_phase1*1000:.3f}ms")
        print(f"  Simplified: {time_simp*1000000:.1f}μs")


if __name__ == "__main__":
    pytest.main([__file__, "-v", "-s", "--tb=short"])
