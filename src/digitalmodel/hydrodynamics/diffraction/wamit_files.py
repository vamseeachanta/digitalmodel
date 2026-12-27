"""Native reader and writer for WAMIT numeric output files (#4927).

Reads and writes the WAMIT version 7 numeric output files without OrcFxAPI:

=====  ===============================================  ======================
File   Content                                          Columns per line
=====  ===============================================  ======================
.1     added mass and radiation damping                 PER I J Abar [Bbar]
.3     diffraction excitation force (per unit wave)     PER BETA I Mod Pha Re Im
.4     motion RAOs (per unit wave amplitude)            PER BETA I Mod Pha Re Im
.hst   hydrostatic restoring matrix                     I J Cbar
.8     mean drift force, momentum (far-field)           PER BETA BETA I Mod Pha Re Im
.9     mean drift force, pressure (near-field)          PER BETA BETA I Mod Pha Re Im
=====  ===============================================  ======================

Non-dimensionalisation. WAMIT writes every quantity divided by powers of the
fluid density rho, gravity g, wave amplitude A (= 1 m here) and the length
scale L (ULEN in the WAMIT run). The exponents follow the WAMIT v7 User
Manual, section 4.1 to 4.8. With ``r(i) = 1`` for a rotational mode and ``0``
for a translational mode (mode index i taken modulo 6 for multi-body runs):

* added mass        A_ij = Abar_ij * rho * L**(3 + r(i) + r(j))
* damping           B_ij = Bbar_ij * rho * omega * L**(3 + r(i) + r(j))
* excitation        X_i  = Xbar_i  * rho * g * A * L**(2 + r(i))
* RAO               xi_i = xibar_i * A / L**r(i)
* hydrostatics      C_ij = Cbar_ij * rho * g * L**(2 + r(i) + r(j))
* mean drift        F_i  = Fbar_i  * rho * g * A**2 * L**(1 + r(i))

None of rho, g and L is stored in the numeric files, so the reader and the
writer take them as required keyword arguments: nothing is defaulted silently.

Mode order. In ``.1`` and ``.hst`` lines, I is the force (influenced) mode
and J the motion (radiating) mode, F_i = -A_ij xi_j'' - B_ij xi_j'. At zero
forward speed both matrices are symmetric. Capytaine 3.1.0's own exporter
writes .1 with I and J swapped, which shows only as the solver's numerical
asymmetry.

Periods. The first column is the wave period in seconds (WAMIT default
IPEROUT=1). In the .1 file PER = -1 marks the zero-frequency (infinite
period) limit and PER = 0 the infinite-frequency (zero period) limit; only
added mass is written for those two lines.

Phase. WAMIT complex amplitudes use the time factor exp(+i omega t): the
physical signal is Re(X exp(i omega t)), so a positive phase is a lead on the
incident wave crest at the body origin. Capytaine uses exp(-i omega t), so
the Capytaine converters take the complex conjugate.

Missing entries. WAMIT omits modes that were not solved. Matrices (.1, .hst)
read missing entries as 0.0. Vectors (.3, .4, .8, .9) read missing entries as
NaN, and the writer skips NaN entries, so a sparse file stays sparse.
Bidirectional mean-drift lines (BETA1 != BETA2) are not supported; the reader
counts and skips them (``skipped_bidirectional_lines``).

Round trip. The writer prints 17 significant digits by default, enough for
every float64 to read back bit-for-bit. With ``dimensional=False`` the arrays
hold the file values themselves, so write-then-read reproduces them exactly
(and rewriting gives byte-identical files). Dimensional arrays pass through
one division and one multiplication by rho*g*L**k and agree to rtol 1e-14.
``significant_digits=7`` gives the WAMIT-native look (1.234567E+00) at
5e-7 relative resolution.
"""

from __future__ import annotations

import logging
from dataclasses import dataclass, field, replace
from datetime import datetime
from pathlib import Path
from typing import Dict, Iterable, List, Optional, Sequence, Tuple, Union

import numpy as np

logger = logging.getLogger(__name__)

PathLike = Union[str, Path]

WAMIT_FILE_TYPES: Tuple[str, ...] = ("1", "3", "4", "hst", "8", "9")

# PER sentinels in the .1 file (WAMIT v7 User Manual section 4.1).
PERIOD_ZERO_FREQUENCY = -1.0
PERIOD_INFINITE_FREQUENCY = 0.0

_CAPYTAINE_DOF_INDEX = {
    "surge": 0, "sway": 1, "heave": 2, "roll": 3, "pitch": 4, "yaw": 5,
}


def _rotational(n_dof: int) -> np.ndarray:
    """1 for rotational modes (4-6 of each body), 0 for translations."""
    return (np.arange(n_dof) % 6 >= 3).astype(int)


def _matrix_exponent(n_dof: int, base: int) -> np.ndarray:
    r = _rotational(n_dof)
    return base + r[:, None] + r[None, :]


def _scale(name: str, n_dof: int, rho: float, g: float, length: float):
    """Factor that turns the WAMIT non-dimensional value into SI.

    Damping carries a further factor omega, applied by the caller.
    """
    r = _rotational(n_dof)
    if name in ("added_mass", "damping"):
        return rho * length ** _matrix_exponent(n_dof, 3)
    if name == "hydrostatic_stiffness":
        return rho * g * length ** _matrix_exponent(n_dof, 2)
    if name == "excitation":
        return rho * g * length ** (2 + r)
    if name == "rao":
        return 1.0 / length ** r
    if name in ("mean_drift_momentum", "mean_drift_pressure"):
        return rho * g * length ** (1 + r)
    raise ValueError(f"no WAMIT scale for {name}")


@dataclass
class WamitData:
    """Dimensional (SI) contents of one set of WAMIT numeric files.

    Arrays use WAMIT ordering and the WAMIT exp(+i omega t) phase convention.
    Mode index k in ``range(n_dof)`` is WAMIT mode ``k + 1``.

    Attributes:
        rho: Fluid density (kg/m^3) used to (de)normalise.
        g: Gravitational acceleration (m/s^2).
        length: WAMIT length scale ULEN (m).
        periods: Wave periods (s) in file order, finite and positive.
        headings_deg: Wave headings (deg) in file order.
        n_dof: Number of modes (6 per body).
        added_mass: (n_period, n_dof, n_dof) kg, kg.m, kg.m^2.
        damping: (n_period, n_dof, n_dof) N.s/m, N.s, N.m.s.
        added_mass_zero_frequency: (n_dof, n_dof), PER = -1 line.
        added_mass_infinite_frequency: (n_dof, n_dof), PER = 0 line.
        excitation: (n_period, n_heading, n_dof) complex, N/m and N.m/m.
        rao: (n_period, n_heading, n_dof) complex, m/m and rad/m.
        hydrostatic_stiffness: (n_dof, n_dof) N/m, N, N.m.
        mean_drift_momentum: (n_period, n_heading, n_dof) complex, N/m^2
            and N.m/m^2 (.8, far-field).
        mean_drift_pressure: as above (.9, near-field).
        source_files: Files read into this object.
        skipped_bidirectional_lines: Mean-drift lines with BETA1 != BETA2.
        skipped_moving_origin_lines: Additional .9 moments excluded from fixed-origin data.
        dimensional: False when the arrays hold the WAMIT non-dimensional
            values as written in the files (Abar, Bbar, Xbar ...); the units
            above then do not apply.
    """

    rho: float
    g: float
    length: float
    periods: Optional[np.ndarray] = None
    headings_deg: Optional[np.ndarray] = None
    n_dof: int = 6
    added_mass: Optional[np.ndarray] = None
    damping: Optional[np.ndarray] = None
    added_mass_zero_frequency: Optional[np.ndarray] = None
    added_mass_infinite_frequency: Optional[np.ndarray] = None
    excitation: Optional[np.ndarray] = None
    rao: Optional[np.ndarray] = None
    hydrostatic_stiffness: Optional[np.ndarray] = None
    mean_drift_momentum: Optional[np.ndarray] = None
    mean_drift_pressure: Optional[np.ndarray] = None
    source_files: List[str] = field(default_factory=list)
    skipped_bidirectional_lines: int = 0
    dimensional: bool = True
    skipped_moving_origin_lines: int = 0

    def __post_init__(self) -> None:
        for name in ("rho", "g", "length"):
            value = getattr(self, name)
            if isinstance(value, bool) or not np.isfinite(value) or value <= 0.0:
                raise ValueError(f"{name} must be finite and positive, got {value!r}")
        if self.n_dof <= 0 or self.n_dof % 6:
            raise ValueError(f"n_dof must be a positive multiple of 6, got {self.n_dof}")

    @property
    def omegas(self) -> Optional[np.ndarray]:
        """Angular frequencies (rad/s) matching ``periods``."""
        return None if self.periods is None else 2.0 * np.pi / self.periods

    @property
    def n_bodies(self) -> int:
        return self.n_dof // 6

    def merge(self, other: "WamitData") -> "WamitData":
        """Combine two partial data sets of the same run (same rho, g, L, grids)."""
        for name in ("rho", "g", "length", "dimensional"):
            if getattr(self, name) != getattr(other, name):
                raise ValueError(f"cannot merge WAMIT data with different {name}")
        merged = replace(self, source_files=[*self.source_files, *other.source_files])
        merged.skipped_bidirectional_lines += other.skipped_bidirectional_lines
        merged.skipped_moving_origin_lines += other.skipped_moving_origin_lines
        merged.n_dof = max(self.n_dof, other.n_dof)
        for name in ("periods", "headings_deg"):
            mine, theirs = getattr(self, name), getattr(other, name)
            if mine is None:
                setattr(merged, name, theirs)
            elif theirs is not None and not np.array_equal(mine, theirs):
                raise ValueError(
                    f"cannot merge WAMIT files with different {name}: "
                    f"{len(mine)} vs {len(theirs)} values"
                )
        for name in _ARRAY_FIELDS:
            mine, theirs = getattr(self, name), getattr(other, name)
            if theirs is None:
                continue
            if mine is not None:
                raise ValueError(f"both WAMIT data sets define {name}")
            setattr(merged, name, theirs)
        for name in _ARRAY_FIELDS:
            merged_value = getattr(merged, name)
            if merged_value is not None and merged_value.shape[-1] != merged.n_dof:
                setattr(merged, name, _pad_modes(merged_value, merged.n_dof, name))
        return merged


_ARRAY_FIELDS = (
    "added_mass", "damping", "added_mass_zero_frequency",
    "added_mass_infinite_frequency", "excitation", "rao",
    "hydrostatic_stiffness", "mean_drift_momentum", "mean_drift_pressure",
)
_MATRIX_FIELDS = {
    "added_mass", "damping", "added_mass_zero_frequency",
    "added_mass_infinite_frequency", "hydrostatic_stiffness",
}


def _pad_modes(array: np.ndarray, n_dof: int, name: str) -> np.ndarray:
    """Grow the mode axes of a partial array to n_dof (0 for matrices, NaN for vectors)."""
    if name in _MATRIX_FIELDS:
        out = np.zeros(array.shape[:-2] + (n_dof, n_dof), dtype=array.dtype)
        k = array.shape[-1]
        out[..., :k, :k] = array
        return out
    out = np.full(array.shape[:-1] + (n_dof,), np.nan, dtype=array.dtype)
    out[..., : array.shape[-1]] = array
    return out


# ---------------------------------------------------------------------------
# Parsing helpers
# ---------------------------------------------------------------------------


def _numeric_rows(path: Path) -> List[List[float]]:
    """Numeric rows of a WAMIT file; header and blank lines are skipped."""
    rows: List[List[float]] = []
    with open(path, "r", encoding="utf-8", errors="replace") as handle:
        for line in handle:
            tokens = line.replace("D", "E").replace("d", "e").split()
            if not tokens:
                continue
            try:
                rows.append([float(t) for t in tokens])
            except ValueError:
                # NUMHDR=1 header line or any other text line.
                continue
    if not rows:
        raise ValueError(f"no numeric data in WAMIT file {path}")
    return rows


def _check_columns(path: Path, row: Sequence[float], allowed: Iterable[int]) -> None:
    if len(row) not in tuple(allowed):
        raise ValueError(
            f"{path.name}: unexpected line with {len(row)} columns: {row}"
        )


def _ordered_unique(values: Iterable[float]) -> np.ndarray:
    seen: Dict[float, None] = {}
    for value in values:
        seen.setdefault(value, None)
    return np.array(list(seen), dtype=float)


def _mode_index(path: Path, value: float) -> int:
    if value != int(value) or value < 1:
        raise ValueError(f"{path.name}: invalid mode index {value}")
    return int(value) - 1


def _read_1(path: Path, rho: float, g: float, length: float, dimensional: bool) -> WamitData:
    rows = _numeric_rows(path)
    for row in rows:
        _check_columns(path, row, (4, 5))
    special = {PERIOD_ZERO_FREQUENCY, PERIOD_INFINITE_FREQUENCY}
    n_dof = 6 * int(np.ceil(max(max(r[1], r[2]) for r in rows) / 6))
    periods = _ordered_unique(r[0] for r in rows if r[0] not in special)
    if np.any(periods < 0):
        raise ValueError(f"{path.name}: negative period other than the -1 sentinel")
    p_index = {p: k for k, p in enumerate(periods)}

    a_bar = np.zeros((len(periods), n_dof, n_dof))
    b_bar = np.zeros((len(periods), n_dof, n_dof))
    present = np.zeros((len(periods), n_dof, n_dof), dtype=bool)
    limits = {p: None for p in special}
    for row in rows:
        per, i, j = row[0], _mode_index(path, row[1]), _mode_index(path, row[2])
        if per in special:
            if limits[per] is None:
                limits[per] = np.zeros((n_dof, n_dof))
            limits[per][i, j] = row[3]
            continue
        if len(row) != 5:
            raise ValueError(f"{path.name}: period {per} line lacks the damping column")
        a_bar[p_index[per], i, j] = row[3]
        b_bar[p_index[per], i, j] = row[4]
        present[p_index[per], i, j] = True

    # D2-14: WAMIT omits entries that are zero by symmetry, so an (i, j)
    # entry absent at every period stays zero. An entry written at some
    # periods but absent at others is truncated data, not a zero
    # coefficient, and is refused.
    if len(periods):
        partial = present.any(axis=0) & ~present.all(axis=0)
        if partial.any():
            missing = [
                (float(periods[k]), int(i) + 1, int(j) + 1)
                for i, j in zip(*np.nonzero(partial))
                for k in np.nonzero(~present[:, i, j])[0]
            ]
            raise ValueError(
                f"{path.name}: {len(missing)} added-mass/damping entries "
                f"(period, i, j) are missing at some periods but present at "
                f"others, e.g. {missing[:6]}"
            )

    scale = _scale("added_mass", n_dof, rho, g, length) if dimensional else 1.0
    omega_factor = (2.0 * np.pi / periods)[:, None, None] if dimensional else 1.0
    data = WamitData(
        rho=rho, g=g, length=length, n_dof=n_dof, source_files=[str(path)],
        dimensional=dimensional,
    )
    if len(periods):
        data.periods = periods
        data.added_mass = a_bar * scale
        data.damping = b_bar * scale * omega_factor
    if limits[PERIOD_ZERO_FREQUENCY] is not None:
        data.added_mass_zero_frequency = limits[PERIOD_ZERO_FREQUENCY] * scale
    if limits[PERIOD_INFINITE_FREQUENCY] is not None:
        data.added_mass_infinite_frequency = limits[PERIOD_INFINITE_FREQUENCY] * scale
    return data


def _read_vector(
    path: Path, *, drift: bool
) -> Tuple[np.ndarray, np.ndarray, int, np.ndarray, int, int]:
    """Parse .3/.4 (7 columns) or .8/.9 (8 columns) into a non-dim complex array."""
    rows = _numeric_rows(path)
    ncol = 8 if drift else 7
    for row in rows:
        _check_columns(path, row, (ncol,))
    skipped = moving = 0
    if drift:
        kept = [r for r in rows if r[1] == r[2]]
        skipped = len(rows) - len(kept)
        if skipped:
            logger.warning(
                "%s: skipped %d bidirectional mean-drift lines (BETA1 != BETA2)",
                path.name, skipped,
            )
        if path.suffix == ".9":
            # WAMIT 7.4 §5.2. Keep only moments about the fixed origin.
            fixed = [r for r in kept if r[3] not in (-4, -5, -6)]
            moving = len(kept) - len(fixed)
            if moving:
                logger.warning("%s: skipped %d moving-origin moments", path.name, moving)
            kept = fixed
        rows = [[r[0], r[1], *r[3:]] for r in kept]
        if not rows:
            raise ValueError(f"{path.name}: no unidirectional mean-drift lines")
    periods = _ordered_unique(r[0] for r in rows)
    headings = _ordered_unique(r[1] for r in rows)
    if np.any(periods <= 0):
        raise ValueError(f"{path.name}: periods must be positive")
    n_dof = 6 * int(np.ceil(max(r[2] for r in rows) / 6))
    p_index = {p: k for k, p in enumerate(periods)}
    h_index = {h: k for k, h in enumerate(headings)}
    values = np.full((len(periods), len(headings), n_dof), np.nan + 0j)
    for row in rows:
        i = _mode_index(path, row[2])
        values[p_index[row[0]], h_index[row[1]], i] = complex(row[5], row[6])
    return periods, headings, n_dof, values, skipped, moving


def _read_hst(path: Path, rho: float, g: float, length: float, dimensional: bool) -> WamitData:
    rows = _numeric_rows(path)
    for row in rows:
        _check_columns(path, row, (3,))
    n_dof = 6 * int(np.ceil(max(max(r[0], r[1]) for r in rows) / 6))
    c_bar = np.zeros((n_dof, n_dof))
    for row in rows:
        c_bar[_mode_index(path, row[0]), _mode_index(path, row[1])] = row[2]
    scale = _scale("hydrostatic_stiffness", n_dof, rho, g, length) if dimensional else 1.0
    return WamitData(
        rho=rho, g=g, length=length, n_dof=n_dof, dimensional=dimensional,
        hydrostatic_stiffness=c_bar * scale, source_files=[str(path)],
    )


_VECTOR_FIELD = {
    "3": "excitation", "4": "rao",
    "8": "mean_drift_momentum", "9": "mean_drift_pressure",
}


def _file_type(path: Path) -> str:
    suffix = path.suffix.lower().lstrip(".")
    if suffix not in WAMIT_FILE_TYPES:
        raise ValueError(
            f"unsupported WAMIT file type '.{suffix}'; expected one of "
            + ", ".join(f".{t}" for t in WAMIT_FILE_TYPES)
        )
    return suffix


def read_wamit_file(
    path: PathLike, *, rho: float, g: float, length: float, dimensional: bool = True,
) -> WamitData:
    """Read one WAMIT numeric file (.1 .3 .4 .hst .8 .9) into SI units.

    Args:
        path: File path; the suffix selects the format.
        rho: Fluid density used in the run (kg/m^3).
        g: Gravitational acceleration used in the run (m/s^2).
        length: WAMIT length scale ULEN (m).
        dimensional: False keeps the file's non-dimensional values (the
            scales are still recorded so the data can be written back).

    Returns:
        WamitData with only the fields that file carries.
    """
    path = Path(path)
    if not path.is_file():
        raise FileNotFoundError(f"WAMIT file not found: {path}")
    kind = _file_type(path)
    WamitData(rho=rho, g=g, length=length)  # validate the scales up front
    if kind == "1":
        return _read_1(path, rho, g, length, dimensional)
    if kind == "hst":
        return _read_hst(path, rho, g, length, dimensional)

    drift = kind in ("8", "9")
    periods, headings, n_dof, values, skipped, moving = _read_vector(path, drift=drift)
    name = _VECTOR_FIELD[kind]
    scale = _scale(name, n_dof, rho, g, length) if dimensional else 1.0
    data = WamitData(
        rho=rho, g=g, length=length, periods=periods, headings_deg=headings,
        n_dof=n_dof, source_files=[str(path)], skipped_bidirectional_lines=skipped,
        skipped_moving_origin_lines=moving,
        dimensional=dimensional,
    )
    setattr(data, name, values * scale)
    return data


def read_wamit(
    stem: PathLike,
    *,
    rho: float,
    g: float,
    length: float,
    file_types: Optional[Sequence[str]] = None,
    dimensional: bool = True,
) -> WamitData:
    """Read every WAMIT numeric file that exists for ``stem``.

    Args:
        stem: Path without suffix, e.g. ``run/sphere`` for ``run/sphere.1``.
        rho, g, length: Normalisation scales, see :func:`read_wamit_file`.
        file_types: Subset of ``WAMIT_FILE_TYPES``; all present files by default.
            A requested type that is missing raises FileNotFoundError.
        dimensional: False keeps the files' non-dimensional values.

    Returns:
        Merged WamitData. Files of one run must share periods and headings.
    """
    stem = Path(stem)
    requested = tuple(file_types) if file_types is not None else WAMIT_FILE_TYPES
    unknown = set(requested) - set(WAMIT_FILE_TYPES)
    if unknown:
        raise ValueError(f"unsupported WAMIT file types: {sorted(unknown)}")
    data: Optional[WamitData] = None
    for kind in requested:
        path = stem.with_name(f"{stem.name}.{kind}")
        if not path.is_file():
            if file_types is not None:
                raise FileNotFoundError(f"WAMIT file not found: {path}")
            continue
        part = read_wamit_file(
            path, rho=rho, g=g, length=length, dimensional=dimensional,
        )
        data = part if data is None else data.merge(part)
    if data is None:
        raise FileNotFoundError(f"no WAMIT numeric files found for {stem}")
    return data


# ---------------------------------------------------------------------------
# Writer
# ---------------------------------------------------------------------------


def _fmt(value: float, digits: int) -> str:
    width = digits + 8
    return f"{value:{width}.{digits - 1}E}"


def _fmt_period(value: float, digits: int) -> str:
    return _fmt(float(value), digits)


def _vector_lines(
    values_bar: np.ndarray,
    periods: np.ndarray,
    headings: np.ndarray,
    digits: int,
    drift: bool,
) -> List[str]:
    lines = []
    for p, per in enumerate(periods):
        for h, beta in enumerate(headings):
            for i in range(values_bar.shape[2]):
                x = values_bar[p, h, i]
                if np.isnan(x.real) or np.isnan(x.imag):
                    continue
                head = f"{_fmt_period(per, digits)}{_fmt(beta, digits)}"
                if drift:
                    head += _fmt(beta, digits)
                lines.append(
                    f"{head}{i + 1:6d}{_fmt(abs(x), digits)}"
                    f"{_fmt(np.degrees(np.angle(x)), digits)}"
                    f"{_fmt(x.real, digits)}{_fmt(x.imag, digits)}"
                )
    return lines


def _require(data: WamitData, *names: str) -> None:
    missing = [n for n in names if getattr(data, n) is None]
    if missing:
        raise ValueError(f"WamitData lacks {', '.join(missing)}")


def write_wamit(
    data: WamitData,
    stem: PathLike,
    *,
    file_types: Optional[Sequence[str]] = None,
    significant_digits: int = 17,
    header: bool = False,
) -> List[Path]:
    """Write WAMIT numeric files from SI data, non-dimensionalised with data.rho, g, length.

    Args:
        data: Dimensional data in WAMIT mode order and phase convention.
        stem: Output path without suffix; parent directories are created.
        file_types: Types to write; by default every type ``data`` can fill.
        significant_digits: 17 (default) reads back bit-exact in
            non-dimensional form; 7 matches WAMIT's own 1.234567E+00 layout.
        header: Write a one-line text header (WAMIT NUMHDR=1 style).

    Returns:
        Paths written, in WAMIT_FILE_TYPES order.
    """
    if not 2 <= significant_digits <= 17:
        raise ValueError("significant_digits must be between 2 and 17")
    available = {
        "1": data.added_mass is not None or data.added_mass_zero_frequency is not None
        or data.added_mass_infinite_frequency is not None,
        "3": data.excitation is not None,
        "4": data.rao is not None,
        "hst": data.hydrostatic_stiffness is not None,
        "8": data.mean_drift_momentum is not None,
        "9": data.mean_drift_pressure is not None,
    }
    if file_types is None:
        kinds = [k for k in WAMIT_FILE_TYPES if available[k]]
    else:
        requested = set(file_types)
        kinds = [k for k in WAMIT_FILE_TYPES if k in requested]
        missing = [k for k in kinds if not available[k]]
        if missing:
            raise ValueError(f"no data for requested WAMIT file types: {missing}")
        unknown = requested - set(WAMIT_FILE_TYPES)
        if unknown:
            raise ValueError(f"unsupported WAMIT file types: {sorted(unknown)}")
    if "9" in kinds and data.skipped_moving_origin_lines:
        # WAMIT 7.4 §5.2: modes -4..-6 are moments about the moving origin.
        # The reader keeps only fixed-origin moments, so a .9 written from this
        # object would drop them, and would destroy them if it replaced the source.
        raise ValueError(
            f"refusing to write .9: {data.skipped_moving_origin_lines} moving-origin "
            "moments (modes -4, -5, -6) read from the source are not held; set "
            "skipped_moving_origin_lines = 0 to write the fixed-origin data only"
        )
    stem = Path(stem)
    stem.parent.mkdir(parents=True, exist_ok=True)
    digits = significant_digits
    n = data.n_dof

    def scale(name):
        if not data.dimensional:
            return 1.0
        return _scale(name, n, data.rho, data.g, data.length)

    written: List[Path] = []
    for kind in kinds:
        lines: List[str] = []
        if kind == "1":
            a_scale = scale("added_mass")
            for per, matrix in (
                (PERIOD_ZERO_FREQUENCY, data.added_mass_zero_frequency),
                (PERIOD_INFINITE_FREQUENCY, data.added_mass_infinite_frequency),
            ):
                if matrix is None:
                    continue
                a_bar = matrix / a_scale
                for i in range(n):
                    for j in range(n):
                        lines.append(
                            f"{_fmt_period(per, digits)}{i + 1:6d}{j + 1:6d}"
                            f"{_fmt(a_bar[i, j], digits)}"
                        )
            if data.added_mass is not None or data.damping is not None:
                _require(data, "periods", "added_mass", "damping")
                omegas = data.omegas if data.dimensional else np.ones(len(data.periods))
                for p, per in enumerate(data.periods):
                    a_bar = data.added_mass[p] / a_scale
                    b_bar = data.damping[p] / (a_scale * omegas[p])
                    for i in range(n):
                        for j in range(n):
                            lines.append(
                                f"{_fmt_period(per, digits)}{i + 1:6d}{j + 1:6d}"
                                f"{_fmt(a_bar[i, j], digits)}{_fmt(b_bar[i, j], digits)}"
                            )
        elif kind == "hst":
            _require(data, "hydrostatic_stiffness")
            c_bar = data.hydrostatic_stiffness / scale("hydrostatic_stiffness")
            for i in range(n):
                for j in range(n):
                    lines.append(f"{i + 1:6d}{j + 1:6d}{_fmt(c_bar[i, j], digits)}")
        else:
            name = _VECTOR_FIELD[kind]
            _require(data, "periods", "headings_deg", name)
            values_bar = np.asarray(getattr(data, name), dtype=complex) / scale(name)
            lines = _vector_lines(
                values_bar, data.periods, data.headings_deg, digits,
                drift=kind in ("8", "9"),
            )
        path = stem.with_name(f"{stem.name}.{kind}")
        text = "\n".join(lines) + "\n"
        if header:
            stamp = datetime.now().strftime("%d-%b-%Y  %H:%M:%S")
            text = f" WAMIT-format numeric output -- {path.name}  {stamp}\n" + text
        path.write_text(text, encoding="utf-8")
        written.append(path)
    return written


# ---------------------------------------------------------------------------
# Converters
# ---------------------------------------------------------------------------


def to_diffraction_results(
    data: WamitData,
    vessel_name: str,
    *,
    water_depth: float = float("inf"),
    body: int = 0,
    analysis_tool: str = "WAMIT",
):
    """Build DiffractionResults (one body) for the diffraction comparators.

    Frequencies are sorted ascending. RAO phases stay a lead in degrees
    (phase_convention ``iso_lead``); headings are the first heading axis.
    Matrix quantities absent from ``data`` are zero-filled with matrix
    source ``placeholder`` so the comparator refuses them rather than
    claiming agreement. Absent RAO DOFs and missing RAO cells are NaN.
    """
    from digitalmodel.hydrodynamics.diffraction.wamit_reference_loader import (
        WamitReferenceLoader,
    )

    if data.periods is None:
        raise ValueError("WamitData has no periods")
    if not data.dimensional:
        raise ValueError("to_diffraction_results needs dimensional WamitData")
    if not 0 <= body < data.n_bodies:
        raise ValueError(f"body {body} not in data with {data.n_bodies} bodies")
    sl = slice(6 * body, 6 * body + 6)
    omegas = data.omegas
    order = np.argsort(omegas)
    headings = data.headings_deg if data.headings_deg is not None else np.array([0.0])

    rao_data = {}
    if data.rao is not None:
        rao = data.rao[order][:, :, sl]
        for k, name in enumerate(("surge", "sway", "heave", "roll", "pitch", "yaw")):
            values = rao[:, :, k]
            if np.all(np.isnan(values)):
                continue
            # D2-14: missing cells stay NaN (missing data), never zero.
            rao_data[name] = {
                "magnitude": np.abs(values) if k < 3 else np.degrees(np.abs(values)),
                "phase": np.degrees(np.angle(values)),
            }

    def matrices(array):
        if array is None:
            return None
        return [
            {"frequency": float(omegas[p]), "matrix": array[p][sl, sl]}
            for p in order
        ]

    results = WamitReferenceLoader._build_results(
        vessel_name=vessel_name,
        water_depth=water_depth,
        frequencies_rad_s=list(omegas[order]),
        headings_deg=list(headings),
        rao_data=rao_data,
        added_mass_data=matrices(data.added_mass),
        damping_data=matrices(data.damping),
        source=", ".join(data.source_files) or "WamitData",
    )
    for part in (results, results.raos, results.added_mass, results.damping):
        part.analysis_tool = analysis_tool
    if data.added_mass_infinite_frequency is not None:
        from digitalmodel.hydrodynamics.diffraction.output_schemas import (
            HydrodynamicMatrix,
        )
        from digitalmodel.hydrodynamics.diffraction.wamit_reference_loader import (
            _default_units,
        )

        results.added_mass.infinite_frequency = HydrodynamicMatrix(
            matrix=data.added_mass_infinite_frequency[sl, sl].copy(),
            frequency=float("inf"),
            matrix_type="added_mass",
            units=_default_units("added_mass"),
            source="solver",
        )
    results.phase_convention = "iso_lead"
    results.notes = (
        "WAMIT exp(+i omega t) convention; phase is a lead in degrees on the "
        f"incident wave at the body origin. rho={data.rho}, g={data.g}, "
        f"L={data.length}."
    )
    return results


def from_capytaine(
    bem_result,
    *,
    length: float,
    rao=None,
    mean_drift=None,
) -> WamitData:
    """Convert a Capytaine BEMResult (optional RAOResult, mean drift) to WamitData.

    Capytaine complex amplitudes use exp(-i omega t) and are conjugated to
    the WAMIT exp(+i omega t) convention. Capytaine headings (rad) become
    degrees. DOFs are mapped by name (Surge ... Yaw); absent DOFs are zero
    in matrices and NaN in vectors. Rotational quantities refer to the
    Capytaine rotation centre, which should be the intended WAMIT body origin.
    ``mean_drift`` is a :class:`~digitalmodel.hydrodynamics.capytaine.mean_drift.MeanDriftResult`
    on the same frequencies and headings: far field fills .8, near field .9.
    Unidirectional mean drift is real, so no conjugation applies.
    """
    names = [str(n).lower() for n in (bem_result.dof_names or [])]
    if not names:
        raise ValueError("BEMResult has no dof_names")
    try:
        index = [_CAPYTAINE_DOF_INDEX[n] for n in names]
    except KeyError as exc:
        raise ValueError(f"unsupported Capytaine DOF {exc.args[0]!r}") from exc
    omegas = np.asarray(bem_result.omegas, dtype=float)
    if np.any(omegas <= 0) or not np.all(np.isfinite(omegas)):
        raise ValueError("WAMIT periods need finite positive frequencies")
    data = WamitData(
        rho=float(bem_result.rho), g=float(bem_result.g), length=length,
        periods=2.0 * np.pi / omegas,
        headings_deg=np.degrees(np.asarray(bem_result.headings, dtype=float)),
        source_files=[f"capytaine:{bem_result.body_name}"],
    )
    ix = np.ix_(index, index)

    def matrix_series(values):
        out = np.zeros((len(omegas), 6, 6))
        out[(slice(None),) + ix] = np.asarray(values, dtype=float)
        return out

    def vector_series(values):
        out = np.full((len(omegas), len(data.headings_deg), 6), np.nan + 0j)
        out[:, :, index] = np.conj(np.asarray(values, dtype=complex))
        return out

    if bem_result.added_mass is not None:
        data.added_mass = matrix_series(bem_result.added_mass)
    if bem_result.radiation_damping is not None:
        data.damping = matrix_series(bem_result.radiation_damping)
    if bem_result.excitation_force is not None:
        data.excitation = vector_series(bem_result.excitation_force)
    if bem_result.hydrostatic_stiffness is not None:
        stiffness = np.zeros((6, 6))
        stiffness[ix] = np.asarray(bem_result.hydrostatic_stiffness, dtype=float)
        data.hydrostatic_stiffness = stiffness
    if rao is not None and rao.rao is not None:
        if (not np.array_equal(rao.omegas, omegas)
                or not np.array_equal(rao.headings, bem_result.headings)):
            raise ValueError("RAO frequencies or headings differ from the BEMResult")
        rao_names = [str(n).lower() for n in (rao.dof_names or names)]
        rao_index = [_CAPYTAINE_DOF_INDEX[n] for n in rao_names]
        values = np.full((len(omegas), len(data.headings_deg), 6), np.nan + 0j)
        values[:, :, rao_index] = np.conj(np.asarray(rao.rao, dtype=complex))
        data.rao = values
    if mean_drift is not None:
        if not (
            np.allclose(mean_drift.omegas, omegas, rtol=1e-12, atol=0.0)
            and np.allclose(mean_drift.headings, bem_result.headings, rtol=1e-12, atol=1e-15)
        ):
            raise ValueError("mean drift frequencies or headings differ from the BEMResult")
        if mean_drift.far_field is not None:
            data.mean_drift_momentum = np.asarray(mean_drift.far_field, dtype=complex).copy()
        if mean_drift.near_field is not None:
            data.mean_drift_pressure = np.asarray(mean_drift.near_field, dtype=complex).copy()
    return data


def motion_rao(
    data: WamitData,
    mass_matrix: np.ndarray,
    *,
    external_stiffness: Optional[np.ndarray] = None,
) -> np.ndarray:
    """Rigid-body motion RAOs from .1, .3 and .hst data (WAMIT .4 content).

    Solves [C + C_ext - omega^2 (M + A) + i omega B] xi = X per frequency
    and heading in the WAMIT exp(+i omega t) convention, so two data sets
    post-processed with the same mass matrix differ only through their
    hydrodynamic coefficients.

    Args:
        data: Dimensional WamitData with added_mass, damping, excitation and
            hydrostatic_stiffness.
        mass_matrix: (n_dof, n_dof) body mass matrix about the body origin.
        external_stiffness: Optional (n_dof, n_dof) mooring stiffness.

    Returns:
        (n_period, n_heading, n_dof) complex RAOs, m/m and rad/m.
    """
    _require(data, "added_mass", "damping", "excitation", "hydrostatic_stiffness")
    if not data.dimensional:
        raise ValueError("motion_rao needs dimensional WamitData")
    n = data.n_dof
    mass = np.asarray(mass_matrix, dtype=float)
    if mass.shape != (n, n):
        raise ValueError(f"mass_matrix must be {n} x {n}")
    stiffness = data.hydrostatic_stiffness + (
        0.0 if external_stiffness is None else np.asarray(external_stiffness, dtype=float)
    )
    if not np.all(np.isfinite(data.excitation)):
        raise ValueError("motion_rao requires finite excitation for every mode")
    excitation = np.asarray(data.excitation, dtype=complex)
    rao = np.empty_like(excitation)
    for p, omega in enumerate(data.omegas):
        impedance = (
            stiffness - omega**2 * (mass + data.added_mass[p]) + 1j * omega * data.damping[p]
        )
        rao[p] = np.linalg.solve(impedance, excitation[p].T).T
    return rao


def select_frequencies(
    data: WamitData, omega_min: float = 0.0, omega_max: float = float("inf"),
) -> WamitData:
    """Copy of ``data`` keeping periods with omega_min <= omega <= omega_max.

    The zero- and infinite-frequency added mass and the hydrostatics are kept.
    """
    if data.periods is None:
        raise ValueError("WamitData has no periods")
    keep = (data.omegas >= omega_min) & (data.omegas <= omega_max)
    if not keep.any():
        raise ValueError(f"no periods with omega in [{omega_min}, {omega_max}]")
    out = replace(data, periods=data.periods[keep].copy())
    for name in ("added_mass", "damping", "excitation", "rao",
                 "mean_drift_momentum", "mean_drift_pressure"):
        value = getattr(data, name)
        if value is not None:
            setattr(out, name, value[keep].copy())
    return out
