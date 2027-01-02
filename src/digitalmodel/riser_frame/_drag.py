"""Optional CPU acceleration for a stochastic beam iteration.

The symmetric system has five subdiagonals. Process each frequency
once to solve for displacement and accumulate relative-velocity variance.
A small pivot gives control back to the pivoted SciPy solve.
Only the constant source below is compiled, in a private temporary directory.
"""
from __future__ import annotations

import shutil
import tempfile
from functools import lru_cache

import numpy as np

from digitalmodel.common import validate

_SIGNATURE = """
int sweep(int n, int ne, int nf, int np, const double *k, const double *m,
          const double *c, const double *omega, const double *drag,
          const double *coupling, const double *load, const long long *free_dof,
          const long long *fixed, const double *cosine, const double *sine,
          const double *length, const void *motion, const void *base,
          const void *water, const double *weights, const unsigned char *active,
          double *variance, void *displacement, void *workspace)
"""

_SOURCE = """
#include <complex.h>
#include <math.h>
#include <string.h>
enum { B = 5, RHS = B + 1 };
typedef double complex z;
""" + _SIGNATURE + """
{
    z (*a)[RHS + 1] = workspace;
    for (int f = 0; f < nf; ++f) {
        const double w = omega[f];
        const z *v = (const z *)water + (size_t)ne*f;
        z *u = (z *)displacement + (size_t)3*(ne+1)*f;
        if (active[f]) {
            memset(u, 0, sizeof(z)*3*(ne+1));
            const z *p = (const z *)motion + (size_t)np*f;
            const z *b = (const z *)base + (size_t)n*f;
            // Consistent element forces. The displacement row is initially zero.
            for (int e = 0; e < ne; ++e) {
                z force = drag[e]*v[e];
                for (int j = 0; j < 6; ++j) u[3*e+j] += force*load[6*e+j];
            }
            for (int i = 0; i < n; ++i) {
                for (int d = 0; d <= B; ++d) {
                    int q = d*n+i;
                    a[i][d] = (k[q] - w*w*m[q]) + I*(w*c[q]);
                }
                a[i][RHS] = b[i] + u[free_dof[i]];
                // Only the end elements touch prescribed degrees of freedom.
                if (i < 6 || i >= n-6)
                    for (int j = 0; j < np; ++j)
                        a[i][RHS] -= I*w*p[j]*coupling[i*np+j];
            }
            for (int j = 0; j < np; ++j) u[fixed[j]] = p[j];

            // Complex symmetric elimination (transpose without conjugation).
            // The lower band and workspace have five zero-padded positions.
            for (int i = 0; i < n; ++i) {
                double pivot = fabs(creal(a[i][0])) + fabs(cimag(a[i][0]));
                if (!(pivot > 1e-10*fabs(k[i])) || !isfinite(pivot)) return 0;
                if (pivot < 1e-150 || pivot > 1e150) return 0;
                z inv = 1.0/a[i][0];
                for (int j = 1; j <= B; ++j) {
                    z t = a[i][j]*inv;
                    for (int d = j; d <= B; ++d) a[i+j][d-j] -= t*a[i][d];
                    a[i+j][RHS] -= t*a[i][RHS];
                    a[i][j] = t;
                }
                a[i][RHS] *= inv;
            }
            for (int i = n-1; i >= 0; --i) {
                z y = a[i][RHS];
                for (int j = 1; j <= B; ++j) y -= a[i][j]*a[i+j][RHS];
                if (!isfinite(creal(y)) || !isfinite(cimag(y))) return 0;
                a[i][RHS] = u[free_dof[i]] = y;
            }
        }
        // Hermite displacement at the midpoint, then trapezoidal integration.
        for (int e = 0; e < ne; ++e) {
            z *q = u + 3*e;
            z mid = 0.5*(cosine[e]*(q[1]+q[4]) - sine[e]*(q[0]+q[3]))
                    + length[e]/8.0*(q[2]-q[5]);
            z rel = v[e] - I*w*mid;
            variance[e] += weights[f]*(creal(rel)*creal(rel) + cimag(rel)*cimag(rel));
        }
    }
    return 1;
}
"""


@lru_cache(maxsize=1)
def drag_kernel():
    """Load the optional C99 loop once per process. SciPy works without it."""
    if not shutil.which("gcc"):
        return None
    try:
        import cffi
    except ImportError:
        return None
    ffi = cffi.FFI()
    ffi.cdef(_SIGNATURE + ";")
    try:
        with tempfile.TemporaryDirectory() as tmp:
            lib = ffi.verify(_SOURCE, tmpdir=tmp, extra_compile_args=[
                "-O3", "-march=native", "-funroll-loops", "-fcx-limited-range",
            ])
    except (ImportError, OSError, cffi.VerificationError):
        return None
    return ffi, lib


def prepare_sweep(kernel, mats, loads, grid, weights, indices):
    """Prepare reusable buffers for one cell on a beam and its wave loads.

    Require finite nonnegative frequency and spectral weight vectors. Active indices
    are optional integer positions. Complex phasors are internal solver data.
    """
    grid = validate.non_negative_values("grid", grid)
    weights = validate.non_negative_values("weights", weights)
    if grid.ndim != 1 or grid.size < 2 or np.any(np.diff(grid) <= 0):
        raise ValueError("grid must be an increasing vector of at least two frequencies")
    ffi, lib = kernel
    n, p = mats.free_dofs.size, mats.prescribed_dofs.size
    nf, ne = grid.size, mats.elem_lengths.size
    if n + p != 3 * (ne + 1) or max(n, nf, ne) > 2**28 or p > 6:
        raise ValueError("invalid beam dimensions")
    active = np.ones(nf, dtype=np.uint8)
    if indices is not None:
        positions = validate.non_negative_values("active indices", indices)
        if positions.ndim != 1 or np.any(positions >= nf) or np.asarray(indices).dtype.kind not in "iu":
            raise ValueError("active indices must be integer positions in the grid")
        active.fill(0)
        active[indices] = 1
    buffers = {}
    for name, arr, shape in (
        ("stiffness", mats.K_ff_band[5:], (6, n)), ("mass", mats.M_ff_band[5:], (6, n)),
        ("grid", grid, (nf,)), ("load", mats._load_vec_g, (ne, 6)),
        ("free", mats.free_dofs, (n,)), ("fixed", mats.prescribed_dofs, (p,)),
        ("cosine", mats.elem_cos, (ne,)), ("sine", mats.elem_sin, (ne,)),
        ("length", mats.elem_lengths, (ne,)), ("motion", loads.prescribed, (nf, p)),
        ("base", loads.rhs, (nf, n)), ("water", loads.velocity, (nf, ne)),
        ("weights", weights, (nf,)),
    ):
        if arr.shape != shape:
            raise ValueError(f"wrong shape for {name}")
        if name in ("free", "fixed"):
            if arr.dtype != np.int64 or np.any(validate.non_negative_values(name, arr) >= n + p):
                raise ValueError(f"invalid {name} indices")
            buffers[name] = ffi.from_buffer("long long[]", np.ascontiguousarray(arr))
        elif name in ("motion", "base", "water"):
            if arr.dtype != np.complex128:
                raise ValueError(f"expected complex phasors for {name}")
            buffers[name] = ffi.from_buffer(np.ascontiguousarray(arr))
        else:
            buffers[name] = ffi.from_buffer("double[]", np.ascontiguousarray(validate.finite_values(name, arr)))
    u = np.zeros((nf, n + p), dtype=np.complex128)
    work = np.zeros((n + 5, 7), dtype=np.complex128)
    active_buf = ffi.from_buffer("unsigned char[]", active)

    def sweep(drag, damping, coupling):
        """Use nonnegative element drag and finite band and boundary damping matrices."""
        drag = validate.non_negative_values("drag", drag)
        damping = validate.finite_values("damping", damping)
        coupling = validate.finite_values("coupling", coupling)
        if drag.shape != (ne,) or damping.shape != (11, n) or coupling.shape != (n, p):
            raise ValueError("damping arrays do not match the assembled beam")
        variance = np.zeros(ne)
        ok = lib.sweep(
            n, ne, nf, p, buffers["stiffness"], buffers["mass"],
            ffi.from_buffer("double[]", np.ascontiguousarray(damping[5:])), buffers["grid"],
            ffi.from_buffer("double[]", np.ascontiguousarray(drag)),
            ffi.from_buffer("double[]", np.ascontiguousarray(coupling)),
            buffers["load"], buffers["free"], buffers["fixed"], buffers["cosine"], buffers["sine"],
            buffers["length"], buffers["motion"], buffers["base"], buffers["water"], buffers["weights"],
            active_buf, ffi.from_buffer("double[]", variance), ffi.from_buffer(u), ffi.from_buffer(work),
        )
        return (u, np.sqrt(variance)) if ok else None

    return sweep
