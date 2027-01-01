"""Numerical and validation uncertainty beyond the three-grid index (#4835).

`digitalmodel.verification` covers three grids. This module covers:

1. `least_squares_uncertainty`: discretisation uncertainty from four or more
   grids, with the fall-back error models.
   [EH] L. Eca and M. Hoekstra, J. Comput. Phys. 262 (2014) 104-130: Sections
   2.3, 2.4 and 3, Appendix A (rules) and Appendix B (fits, deviations).
   The same method is Section 3.2 of [ITTC].
2. `settled_window_uncertainty`: iterative uncertainty, half the range over the
   last two periods of oscillation.
   [ITTC-EX] ITTC 7.5-03-02-01, Revision 02 (2024), Section 2.3.1.
3. `repeat_run_uncertainty`: spread of repeated runs.
   [GUM] JCGM 100:2008, 4.2.1 to 4.2.3, 4.2.6, G.3.3 and Table G.2.
4. `combined_numerical_uncertainty`: [ITTC] Eq. (22), root sum of squares, or
   the simple sum of [NIST] NISTIR 8298 (2020), Eq. (14).
5. `validation_statement`: [ITTC] ITTC 7.5-03-01-01, Revision 05 (2024),
   Section 4.1, with the input term of [NIST] Eq. (10).
6. `cfdverify_comparison`: optional comparator for `least_squares_uncertainty`
   against cfdverify 0.0.3 (https://github.com/ORNL/cfd-verify, MIT), extra
   ``eh`` (#9688). The repository function stays the calculator.

Addresses, dates read, file hashes, the worked examples and what is left out:
docs/domains/cfd/numerical-uncertainty.md.

Every uncertainty here is an expanded one at about 95 % coverage ([EH] Section
3). Supply all terms at that level and in the unit of the result.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Literal, Sequence

import numpy as np

from digitalmodel.common.validate import finite_values
from digitalmodel.verification import GridConvergenceError

__all__ = [
    "LeastSquaresUncertainty",
    "PowerSeriesFit",
    "RepeatRunUncertainty",
    "SettledWindow",
    "ValidationStatement",
    "cfdverify_available",
    "cfdverify_comparison",
    "combined_numerical_uncertainty",
    "fit_power_series",
    "least_squares_uncertainty",
    "repeat_run_uncertainty",
    "settled_window_uncertainty",
    "validation_statement",
]

MIN_GRIDS = 4
ORDER_LOW, ORDER_HIGH = 0.5, 2.0  # [EH] 2.4.1: accepted observed order
ORDER_HIGH_SAFETY = 2.1  # [EH] Section 3 and footnote 4
FS_RELIABLE, FS_OTHER = 1.25, 3.0  # [EH] Section 3
# Search range for the observed order. A numerical limit of this module, not a
# rule of the sources; a minimum on the limit counts as "order not established".
ORDER_SEARCH_LIMIT = 10.0
ORDER_ZERO = 1e-6  # a fitted order below this is zero to rounding

Model = Literal["p", "1", "2", "12"]


@dataclass(frozen=True)
class PowerSeriesFit:
    """phi = phi0 + sum(alpha_k * (h / h_finest)**exponent_k)."""

    model: Model  # "p": free order; "1": h; "2": h**2; "12": h and h**2
    weighted: bool  # weights proportional to 1/h, [EH] Eq. (16)
    phi0: float
    alpha: tuple[float, ...]
    exponents: tuple[float, ...]
    sigma: float  # standard deviation of the fit, [EH] Appendix B
    order_at_search_limit: bool = False

    def error(self, h_ratio: float) -> float:
        """Signed error estimate phi - phi0 at a relative grid size."""
        return sum(a * h_ratio**e for a, e in zip(self.alpha, self.exponents, strict=True))

    def value(self, h_ratio: float) -> float:
        return self.phi0 + self.error(h_ratio)


@dataclass(frozen=True)
class LeastSquaresUncertainty:
    """Result for grids sorted fine to coarse. The bound is for the finest."""

    h: tuple[float, ...]
    f: tuple[float, ...]
    # "monotonic" in the sense of [EH] 2.4.1: the fitted order is positive. Single
    # grids may still lie off the trend; sigma and the bound then carry that.
    behaviour: Literal["monotonic", "oscillatory", "anomalous"]
    order: float | None  # None when oscillatory or no positive order is found
    free_order_fits: tuple[PowerSeriesFit, PowerSeriesFit]  # plain, weighted
    fit: PowerSeriesFit  # the fit the error estimate comes from
    data_range: float  # [EH] Eq. (19)
    safety_factor: float
    error_estimate: float  # signed, finest grid
    uncertainty: float  # finest grid
    uncertainty_by_grid: tuple[float, ...]

    @property
    def scatter_ratio(self) -> float:
        """sigma / data range; 1 or more marks a poor error estimate."""
        return self.fit.sigma / self.data_range

    @property
    def interval(self) -> tuple[float, float]:
        return self.f[0] - self.uncertainty, self.f[0] + self.uncertainty


def _grids(h: Sequence[float], f: Sequence[float]) -> tuple[np.ndarray, np.ndarray]:
    sizes, values = np.asarray(h, dtype=float), np.asarray(f, dtype=float)
    if sizes.ndim != 1 or sizes.shape != values.shape:
        raise GridConvergenceError("need paired one-dimensional sizes and values")
    if len(sizes) < MIN_GRIDS:
        raise GridConvergenceError(
            f"the least-squares method needs at least {MIN_GRIDS} grids, got {len(sizes)}"
        )
    if not (np.isfinite(sizes).all() and (sizes > 0).all()):
        raise GridConvergenceError("grid sizes must be positive and finite")
    if not np.isfinite(values).all():
        raise GridConvergenceError("values must be finite")
    rank = np.argsort(sizes)
    sizes, values = sizes[rank], values[rank]
    if (np.diff(sizes) <= 1e-9 * sizes[1:]).any():
        raise GridConvergenceError("two grids have the same size")
    return sizes, values


def _solve(
    r: np.ndarray, f: np.ndarray, w: np.ndarray, exponents: tuple[float, ...]
) -> tuple[float, tuple[float, ...], float]:
    """Linear least squares for fixed exponents: phi0, alpha, sum of w*res**2."""
    # (r**e - 1) / e stays well conditioned as e tends to 0.
    basis = np.column_stack([np.expm1(e * np.log(r)) / e for e in exponents])
    scale = np.abs(basis).max(axis=0)
    root = np.sqrt(w)[:, None]
    mean_b, mean_f = w @ basis, w @ f
    slope = np.linalg.lstsq(
        root * (basis - mean_b) / scale, root[:, 0] * (f - mean_f), rcond=None
    )[0] / scale
    residual = f - mean_f - (basis - mean_b) @ slope
    alpha = tuple(float(s / e) for s, e in zip(slope, exponents, strict=True))
    phi0 = float(mean_f - mean_b @ slope) - sum(alpha)
    return phi0, alpha, float(w @ residual**2)


def fit_power_series(
    h: Sequence[float], f: Sequence[float], model: Model, *, weighted: bool
) -> PowerSeriesFit:
    """One fit of [EH] Appendix B, for sizes and values in any order.

    The free-order fit returns the order of least deviation, which is negative
    for data that move further apart on refinement.
    """
    sizes, values = _grids(h, f)
    n = len(sizes)
    r = sizes / sizes[0]
    w = 1 / r if weighted else np.ones(n)
    w = w / w.sum()
    at_limit = False
    if model == "p":
        from scipy.optimize import minimize_scalar

        def cost(p: float) -> float:
            p = p if abs(p) > 1e-9 else 1e-9
            return math.sqrt(_solve(r, values, w, (p,))[2])

        trial = np.linspace(-ORDER_SEARCH_LIMIT, ORDER_SEARCH_LIMIT, 401)
        best = int(np.argmin([cost(p) for p in trial]))
        at_limit = best in (0, len(trial) - 1)
        order = float(trial[best])
        if not at_limit:
            order = float(
                minimize_scalar(
                    cost,
                    bounds=(trial[best - 1], trial[best + 1]),
                    method="bounded",
                    options={"xatol": 1e-10},
                ).x
            )
        exponents: tuple[float, ...] = (order if abs(order) > 1e-9 else 1e-9,)
        parameters = 3
    else:
        try:
            exponents = {"1": (1.0,), "2": (2.0,), "12": (1.0, 2.0)}[model]
        except KeyError:
            raise ValueError(f"unknown error model {model!r}") from None
        parameters = len(exponents) + 1
    phi0, alpha, square_sum = _solve(r, values, w, exponents)
    # [EH] Appendix B: n_g * w_i in the deviation, so both kinds of fit compare.
    sigma = math.sqrt(n * square_sum / (n - parameters))
    return PowerSeriesFit(model, weighted, phi0, alpha, exponents, sigma, at_limit)


def least_squares_uncertainty(
    h: Sequence[float], f: Sequence[float]
) -> LeastSquaresUncertainty:
    """Discretisation uncertainty of Eca and Hoekstra (2014), four or more grids.

    `h` is a typical cell size, for example (volume / cells)**(1/3), of grids
    that are geometrically similar; only ratios matter. Iterative error must be
    negligible against the grid changes ([EH] Section 2.4). The method is for
    schemes of first or second order.

    Error model ([EH] Appendix A): the free-order fit when 0.5 <= p <= 2, else
    the best of h and h**2 when p > 2, else the best of h, h**2 and h + h**2.
    Each is fitted with and without weights; the least deviation wins.

    Oscillatory data are an anomalous case in [EH] Section 2.4: the order is
    not used, the h, h**2 and h + h**2 fits apply and the safety factor is 3.
    [EH] gives no test for oscillation. Here data are called oscillatory when
    every successive difference changes sign from one grid to the next.
    """
    sizes, values = _grids(h, f)
    n = len(sizes)
    spread = float(values.max() - values.min())
    if spread <= 8 * np.finfo(float).eps * float(np.abs(values).max()):
        raise GridConvergenceError(
            "all grids gave the same value; the data range is zero and no error can be fitted"
        )
    data_range = spread / (n - 1)

    def best(models: tuple[Model, ...]) -> PowerSeriesFit:
        fits = [
            fit_power_series(sizes, values, m, weighted=w)
            for m in models
            for w in (False, True)
        ]
        return min(fits, key=lambda fit: fit.sigma)

    plain = fit_power_series(sizes, values, "p", weighted=False)
    weighted = fit_power_series(sizes, values, "p", weighted=True)
    change = np.diff(values)
    oscillatory = bool((change[1:] * change[:-1] < 0).all())
    positive = [
        fit
        for fit in (plain, weighted)
        if fit.exponents[0] > ORDER_ZERO and not fit.order_at_search_limit
    ]
    accepted = [fit for fit in positive if ORDER_LOW <= fit.exponents[0] <= ORDER_HIGH]

    behaviour: Literal["monotonic", "oscillatory", "anomalous"]
    order: float | None
    if oscillatory or not positive:
        behaviour = "oscillatory" if oscillatory else "anomalous"
        order = None
        fit = best(("1", "2", "12"))
    else:
        behaviour = "monotonic"
        chosen = min(accepted or positive, key=lambda fit: fit.sigma)
        order = chosen.exponents[0]
        if accepted:
            fit = chosen
        elif order > ORDER_HIGH:
            fit = best(("1", "2"))
        else:
            fit = best(("1", "2", "12"))

    good = fit.sigma < data_range
    reliable = good and order is not None and ORDER_LOW <= order < ORDER_HIGH_SAFETY
    safety = FS_RELIABLE if reliable else FS_OTHER
    bounds = []
    for size, value in zip(sizes / sizes[0], values, strict=True):
        error = abs(fit.error(size))
        rest = fit.sigma + abs(value - fit.value(size))
        if good:  # [EH] Eq. (20)
            bounds.append(float(safety * error + rest))
        else:  # [EH] Eq. (21)
            bounds.append(float(3 * fit.sigma / data_range * (error + rest)))
    return LeastSquaresUncertainty(
        h=tuple(sizes.tolist()),
        f=tuple(values.tolist()),
        behaviour=behaviour,
        order=order,
        free_order_fits=(plain, weighted),
        fit=fit,
        data_range=data_range,
        safety_factor=safety,
        error_estimate=float(fit.error(1.0)),
        uncertainty=bounds[0],
        uncertainty_by_grid=tuple(bounds),
    )


CFDVERIFY_VERSION = "0.0.3"
# Repository choice (#9688), not from a source: two implementations of [EH]
# with different optimisers and start values agree to a few per cent at best.
CFDVERIFY_AGREEMENT_REL = 0.05
_CFDVERIFY_KEY = "System Response Quantity"


def cfdverify_available() -> bool:
    """True when cfdverify at ``CFDVERIFY_VERSION`` is installed."""
    from importlib.metadata import PackageNotFoundError, version

    try:
        return version("cfdverify") == CFDVERIFY_VERSION
    except PackageNotFoundError:
        return False


def _cfdverify_run(r: np.ndarray, f: np.ndarray) -> dict[str, object]:
    """cfdverify's [EH] procedure for one quantity at relative sizes ``r``."""
    import warnings

    import cfdverify.discretization as dis

    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        c = dis.EçaHoekstra2014(r.tolist(), f.tolist())
    return {
        "model": str(c.parameters[_CFDVERIFY_KEY]["model"]).removeprefix("model_"),
        "phi0": float(c.parameters[_CFDVERIFY_KEY]["f_est"]),
        "sigma": float(c.model.std),
        "uncertainty": float(c.u(_CFDVERIFY_KEY, 0)),
    }


def cfdverify_comparison(h: Sequence[float], f: Sequence[float]) -> dict[str, object]:
    """Compare the finest-grid uncertainty with cfdverify 0.0.3. Never averages.

    Domain: `h` and `f` are paired one-dimensional arrays of at least four
    finite reals (``finite_values``), `h` positive with no two sizes equal,
    as for `least_squares_uncertainty`; booleans, masked, complex, time and
    text entries are refused with ValueError, bad grids with
    GridConvergenceError.

    cfdverify gets h divided by the finest size and one quantity per call,
    which avoids two of its 0.0.3 defects (its result depends on the unit of
    h; one sigma is shared by all quantities of a call). Its weighted
    residual is multiplied by w instead of sqrt(w), so its weighted sigma is
    understated; this biases selection toward weighted fits, but an
    unweighted fit can still win. That is not corrected.

    Verdict AGREE when ``|U_cfdverify - U| / U <= CFDVERIFY_AGREEMENT_REL``
    (a ratio on the limit, to rel_tol 1e-9, agrees); else NOT_ESTABLISHED
    with the reason: difference and fit models, a non-finite cfdverify
    result, or cfdverify absent or at another version.
    """
    sizes = finite_values("h", h)
    values = finite_values("f", f)
    ours = least_squares_uncertainty(sizes, values)
    fit = ours.fit
    result: dict[str, object] = {
        "repository": {
            "model": fit.model + ("w" if fit.weighted else ""),
            "phi0": fit.phi0,
            "sigma": fit.sigma,
            "uncertainty": ours.uncertainty,
        },
        "cfdverify_version": CFDVERIFY_VERSION,
    }
    if not cfdverify_available():
        result.update(verdict="NOT_ESTABLISHED",
                      reason=f"cfdverify {CFDVERIFY_VERSION} is not installed (extra 'eh')")
        return result
    r = np.asarray(ours.h) / ours.h[0]
    theirs = _cfdverify_run(r, np.asarray(ours.f))
    result["cfdverify"] = theirs
    u, u_theirs = ours.uncertainty, float(theirs["uncertainty"])  # type: ignore[arg-type]
    if not math.isfinite(u_theirs):
        result.update(verdict="NOT_ESTABLISHED", reason=f"cfdverify uncertainty is {u_theirs!r}")
        return result
    diff = abs(u_theirs - u) / u if u > 0 else (0.0 if u_theirs == 0 else math.inf)
    result["rel_difference"] = diff
    if diff <= CFDVERIFY_AGREEMENT_REL or math.isclose(diff, CFDVERIFY_AGREEMENT_REL, rel_tol=1e-9):
        result["verdict"] = "AGREE"
    else:
        result.update(verdict="NOT_ESTABLISHED", reason=(
            f"uncertainties differ by {100 * diff:.1f} %; fit "
            f"{result['repository']['model']} against {theirs['model']}"))  # type: ignore[index]
    return result


def _finite_series(values: Sequence[float], minimum: int, what: str) -> np.ndarray:
    series = np.asarray(values, dtype=float)
    if series.ndim != 1 or len(series) < minimum:
        raise ValueError(f"{what}: need at least {minimum} values in one dimension")
    if not np.isfinite(series).all():
        raise ValueError(f"{what}: values must be finite")
    return series


@dataclass(frozen=True)
class SettledWindow:
    mean: float  # over the last two periods
    uncertainty: float  # half the range over the last two periods
    drift: float  # mean of the last period minus mean of the one before
    oscillating: bool  # False: the half range is not an oscillation amplitude


def settled_window_uncertainty(
    history: Sequence[float], *, samples_per_period: int
) -> SettledWindow:
    """Iterative uncertainty from the end of a settled history.

    Half the difference of the largest and smallest value over the last two
    periods of oscillation ([ITTC-EX] Section 2.3.1). The caller supplies the
    period in samples and judges settlement; the source gives no limit, so the
    drift is reported without one. `oscillating` is False when the window has
    fewer than the three turning points that two periods contain; the half
    range then measures a drift (or is zero) and can understate the error.
    """
    if int(samples_per_period) != samples_per_period or samples_per_period < 2:
        raise ValueError("samples_per_period must be a whole number of 2 or more")
    period = int(samples_per_period)
    series = _finite_series(history, 2 * period, "history of two periods")
    window = series[-2 * period :]
    change = np.diff(window)
    change = change[change != 0]
    turns = int((change[1:] * change[:-1] < 0).sum())
    return SettledWindow(
        mean=float(window.mean()),
        uncertainty=float(window.max() - window.min()) / 2,
        drift=float(window[period:].mean() - window[:period].mean()),
        oscillating=turns >= 3,
    )


@dataclass(frozen=True)
class RepeatRunUncertainty:
    runs: int
    mean: float
    standard_deviation: float  # experimental, n - 1
    coverage_factor: float  # Student t, 95 %, n - 1 degrees of freedom
    uncertainty_of_mean: float  # for a result reported as the mean of the runs
    uncertainty_of_one_run: float  # for a result reported from a single run


def repeat_run_uncertainty(results: Sequence[float]) -> RepeatRunUncertainty:
    """Type A uncertainty of independent repeats of one run, 95 % two-sided.

    s from [GUM] Eq. (4); standard uncertainty s / sqrt(n) of the mean, Eq.
    (5), or s for one run; times t with n - 1 degrees of freedom (G.3.3, Table
    G.2). Repeats that share a cause of error (same grid, same scheme) say
    nothing about that cause.
    """
    from scipy.stats import t

    series = _finite_series(results, 2, "repeat runs")
    n = len(series)
    s = float(series.std(ddof=1))
    k = float(t.ppf(0.975, n - 1))
    return RepeatRunUncertainty(n, float(series.mean()), s, k, k * s / math.sqrt(n), k * s)


def _uncertainties(**terms: float) -> list[float]:
    for name, value in terms.items():
        if not (math.isfinite(value) and value >= 0):
            raise ValueError(f"{name} must be finite and not negative, got {value}")
    return [float(value) for value in terms.values()]


def combined_numerical_uncertainty(
    *,
    grid: float,
    iterative: float,
    time_step: float = 0.0,
    other: float = 0.0,
    rule: Literal["rss", "sum"] = "rss",
) -> float:
    """Numerical uncertainty from its parts.

    "rss" is [ITTC] Eq. (22): iteration, grid, time step and other parameters.
    "sum" is the conservative sum of [NIST] Eq. (14), for parts that cannot be
    taken as independent. Repeat-run spread enters as `other`.
    """
    terms = _uncertainties(grid=grid, iterative=iterative, time_step=time_step, other=other)
    if rule == "rss":
        return math.hypot(*terms)
    if rule == "sum":
        return math.fsum(terms)
    raise ValueError(f"unknown rule {rule!r}")


@dataclass(frozen=True)
class ValidationStatement:
    error: float  # E = result - data
    uncertainty: float  # U_V
    validated: bool  # |E| < U_V
    text: str


def validation_statement(
    result: float,
    data: float,
    *,
    u_data: float,
    u_input: float,
    u_numerical: float,
) -> ValidationStatement:
    """Compare E = result - data with the validation uncertainty U_V.

    U_V is the root sum of squares of the data, input and numerical terms
    ([ITTC] Eq. (23) has data and numerical; [NIST] Eq. (10) adds input). All
    three are required: pass 0 only for a term known to be negligible. [ITTC]
    Eq. (20) writes E as data minus result; the verdict uses |E|.

    "Validated at level U_V" means the error is inside the noise of the
    comparison. A large U_V makes that easy, so quote U_V with the verdict.
    """
    if not (math.isfinite(result) and math.isfinite(data)):
        raise ValueError("result and data must be finite")
    u_v = math.hypot(*_uncertainties(u_data=u_data, u_input=u_input, u_numerical=u_numerical))
    error = float(result) - float(data)
    validated = abs(error) < u_v
    if validated:
        text = f"validated at level U_V = {u_v:.4g} (|E| = {abs(error):.4g} < U_V)"
    else:
        text = f"not validated: |E| = {abs(error):.4g} is not below U_V = {u_v:.4g}"
    return ValidationStatement(error, u_v, validated, text)
