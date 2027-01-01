"""Pilot: cross-check the least-squares grid uncertainty against cfdverify.

Optional OSS pilot for docs/oss-landscape/openfoam-frontier.md (update of
31 December 2026). cfdverify (https://github.com/ORNL/cfd-verify, MIT, PyPI
``cfdverify``) is an independent implementation of the Eca and Hoekstra (2014)
least-squares procedure for four or more grids. Its docstring states that the
model "has not been fully verified against the original work". It is NOT a
dependency of digitalmodel. Install it in a scratch environment::

    uv pip install cfdverify==0.0.3

The repository function ``digitalmodel.verification_uncertainty.
least_squares_uncertainty`` stays the calculator. cfdverify is called with
grid sizes divided by the finest size and with one quantity per call, which
avoids two defects found in 0.0.3 (see ``unit_dependence`` and
``shared_sigma``). The comparator reports AGREE when the finest-grid
uncertainties differ by at most ``AGREEMENT_REL`` (5 %), otherwise
``NOT_ESTABLISHED`` with the reason.

Run ``python scripts/oss_pilots/openfoam_cfdverify_eh_crosscheck.py`` from the
repository root. Without cfdverify the script prints the repository values only
and exits 0.
"""

from __future__ import annotations

import argparse
import importlib.util
import json
import math
import sys
import warnings
from pathlib import Path
from typing import Any, Sequence

import numpy as np

from digitalmodel.verification_uncertainty import least_squares_uncertainty

ROOT = Path(__file__).resolve().parents[2]
SLOSHING = ROOT / "docs/api/cfd/sloshing-convergence.json"
VERSION = "0.0.3"
AGREEMENT_REL = 0.05
KEY = "System Response Quantity"

# ITTC 7.5-03-01-01 Rev 05 (2024), Tables 3 and 5; values x 10^3. The same
# inputs are pinned in tests/verification/test_verification_uncertainty.py.
JBC_POINTS = (25_088_000, 15_482_880, 9_216_000, 5_483_520, 3_354_624)
JBC_CF = (3.2148, 3.2116, 3.2075, 3.2021, 3.1945)
JBC_CT = (4.0957, 4.0991, 4.1015, 4.1060, 4.1099)
KCS_POINTS = (12_444_794, 7_368_997, 3_432_556, 1_902_446, 1_084_560, 642_810)
KCS_CF = (2.8074, 2.8091, 2.8476, 2.8402, 2.8504, 2.8571)
KCS_CT = (3.0632, 3.0708, 3.1253, 3.1482, 3.1710, 3.1901)
# Printed finest-grid uncertainty (ITTC arithmetic; see numerical-uncertainty.md).
PUBLISHED_U = {"JBC CF": 0.0118, "JBC CT": 0.0286, "KCS CF": 0.1186, "KCS CT": 0.2067}

MMS_H = (1.0, 1.25, 1.5, 2.0, 2.5)


def _size(points: Sequence[int]) -> list[float]:
    return [n ** (-1 / 3) for n in points]


def cases() -> dict[str, tuple[list[float], list[float]]]:
    """Grid families: ITTC JBC and KCS, the committed sloshing record, two MMS."""
    sweep = json.loads(SLOSHING.read_text())["mesh_sweep"]
    return {
        "JBC CF": (_size(JBC_POINTS), list(JBC_CF)),
        "JBC CT": (_size(JBC_POINTS), list(JBC_CT)),
        "KCS CF": (_size(KCS_POINTS), list(KCS_CF)),
        "KCS CT": (_size(KCS_POINTS), list(KCS_CT)),
        "Sloshing frequency, 5 grids": (
            [1 / row["cells_per_breadth"] for row in sweep],
            [row["freq_meas_hz"] for row in sweep],
        ),
        "MMS f = 1 + 0.05 h^1.6": (list(MMS_H), [1 + 0.05 * h**1.6 for h in MMS_H]),
        "MMS f = 1 + 0.02 h + 0.01 h^2": (
            list(MMS_H),
            [1 + 0.02 * h + 0.01 * h**2 for h in MMS_H],
        ),
    }


def cfdverify_available() -> bool:
    if importlib.util.find_spec("cfdverify") is None:
        return False
    from importlib.metadata import version

    return version("cfdverify") == VERSION


def repository(h: Sequence[float], f: Sequence[float]) -> dict[str, Any]:
    r = least_squares_uncertainty(h, f)
    fit = r.fit
    return {
        "behaviour": r.behaviour,
        "order": r.order,
        "model": fit.model + ("w" if fit.weighted else ""),
        "phi0": fit.phi0,
        "sigma": fit.sigma,
        "safety_factor": r.safety_factor,
        "uncertainty": r.uncertainty,
    }


def cfdverify_raw(h: Sequence[float], f: Sequence[float]):
    """cfdverify's EcaHoekstra2014 object for one quantity, sizes as given."""
    import cfdverify.discretization as dis

    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return dis.EçaHoekstra2014(list(map(float, h)), list(map(float, f)))


def cfdverify_result(h: Sequence[float], f: Sequence[float], *, normalise: bool = True) -> dict[str, Any]:
    sizes = np.asarray(h, dtype=float)
    if normalise:
        sizes = sizes / sizes.min()
    c = cfdverify_raw(sizes, f)
    p = c.parameters[KEY]
    return {
        "model": str(p["model"]).removeprefix("model_"),
        "order_fit": float(c.model.p_fit),
        "phi0": float(p["f_est"]),
        "sigma": float(c.model.std),
        "uncertainty": float(c.u(KEY, 0)),
    }


def compare(name: str, h: Sequence[float], f: Sequence[float]) -> dict[str, Any]:
    row: dict[str, Any] = {"case": name, "published_u": PUBLISHED_U.get(name)}
    row["repository"] = repository(h, f)
    if not cfdverify_available():
        row["verdict"] = "cfdverify absent"
        return row
    row["cfdverify"] = cfdverify_result(h, f)
    row["cfdverify_h_as_given"] = cfdverify_result(h, f, normalise=False)
    ours, theirs = row["repository"]["uncertainty"], row["cfdverify"]["uncertainty"]
    row["rel_difference"] = abs(theirs - ours) / ours
    if row["rel_difference"] <= AGREEMENT_REL:
        row["verdict"] = "AGREE"
    else:
        row["verdict"] = "NOT_ESTABLISHED"
        row["reason"] = (
            f"uncertainties differ by {100 * row['rel_difference']:.1f} %; "
            f"fit {row['repository']['model']} against {row['cfdverify']['model']}"
        )
    return row


def rows() -> list[dict[str, Any]]:
    return [compare(name, h, f) for name, (h, f) in cases().items()]


# --- Defect diagnostics for cfdverify 0.0.3 --------------------------------- #


def unit_dependence(name: str = "KCS CF") -> dict[str, float]:
    """Finest-grid uncertainty with h as N^(-1/3) and with h / h_finest.

    Only the unit of h changes. In 0.0.3 the weighted h + h^2 fit starts from
    alpha_2 = alpha_1 and least_squares stops after two evaluations when h is
    small, so the selected error model, and the uncertainty, change.
    """
    h, f = cases()[name]
    return {
        "h_as_given": cfdverify_result(h, f, normalise=False)["uncertainty"],
        "h_normalised": cfdverify_result(h, f, normalise=True)["uncertainty"],
    }


def weighted_sigma(h: Sequence[float], f: Sequence[float]) -> dict[str, float]:
    """Weighted free-order fit: cfdverify's sigma and the Appendix B sigma.

    cfdverify multiplies the residual by w (so it minimises sum w^2 r^2) and
    then forms sigma from n w (w r)^2. Eca and Hoekstra minimise sum w r^2 and
    use sigma^2 = n sum w r^2 / (n - 3). The ratio shows how far the weighted
    deviation is understated, which biases the selection towards weighted fits.
    """
    from cfdverify.discretization.model import EçaHoekstra2014Model as M
    from scipy.optimize import least_squares

    sizes = np.asarray(h, dtype=float)
    sizes = sizes / sizes.min()
    values = np.asarray(f, dtype=float)
    order = np.argsort(sizes)
    sizes, values = sizes[order], values[order]
    n = len(sizes)
    w = (1 / sizes) / np.sum(1 / sizes)
    a0 = (values[-1] - values[0]) / (sizes[-1] - sizes[0])
    fit = least_squares(M.residual_p_weighted, (values[0], a0, 1.0), args=(sizes, values, w))
    phi0, alpha, p = fit.x
    raw = phi0 + alpha * sizes**p - values
    theirs = float(M.fit_std_dev(fit.fun, np.diag(n * w), n, 3))
    appendix_b = math.sqrt(n * float(w @ raw**2) / (n - 3))
    return {"cfdverify": theirs, "appendix_b_same_fit": appendix_b, "ratio": appendix_b / theirs}


def shared_sigma() -> dict[str, float]:
    """JBC CF uncertainty alone and when passed together with JBC CT.

    cfdverify 0.0.3 keeps one sigma on the model ("FIXME, doesn't work for
    multiple keys"), so every quantity uses the sigma of the last one fitted.
    """
    import cfdverify.discretization as dis

    h = np.asarray(_size(JBC_POINTS))
    h = h / h.min()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        both = dis.EçaHoekstra2014(list(h), {"CF": list(JBC_CF), "CT": list(JBC_CT)})
    return {
        "alone": cfdverify_result(h, JBC_CF)["uncertainty"],
        "with_ct": float(both.u("CF", 0)),
    }


def _fmt(x: float | None, digits: int = 5) -> str:
    return "—" if x is None else f"{x:.{digits}g}"


def main(argv: Sequence[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--json", action="store_true", help="print rows as JSON")
    args = parser.parse_args(argv)
    result = rows()
    if args.json:
        print(json.dumps(result, indent=2, default=float))
        return 0
    available = cfdverify_available()
    print(f"cfdverify {VERSION} available: {available}")
    for row in result:
        ours = row["repository"]
        line = (
            f"{row['case']:32s} published U {_fmt(row['published_u'])} | repository "
            f"{ours['model']:3s} p {_fmt(ours['order'], 4)} sigma {_fmt(ours['sigma'], 3)} "
            f"Fs {ours['safety_factor']} U {_fmt(ours['uncertainty'])}"
        )
        if available:
            c, g = row["cfdverify"], row["cfdverify_h_as_given"]
            line += (
                f" | cfdverify {c['model']:5s} p {_fmt(c['order_fit'], 4)} sigma "
                f"{_fmt(c['sigma'], 3)} U {_fmt(c['uncertainty'])} (h as given "
                f"{_fmt(g['uncertainty'])}) | {100 * row['rel_difference']:.1f} % {row['verdict']}"
            )
        print(line)
    if available:
        print("unit dependence, KCS CF:", unit_dependence())
        for name in ("JBC CF", "JBC CT", "Sloshing frequency, 5 grids"):
            print(f"weighted sigma, {name}:", weighted_sigma(*cases()[name]))
        print("shared sigma, JBC CF:", shared_sigma())
    return 0


if __name__ == "__main__":
    sys.exit(main())
