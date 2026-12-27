"""UV-workflow router for pipe out-of-roundness checks.

The DNV-OS-F101 initial ovality parameter is O0 = (Dmax - Dmin) / D.
This workflow reports that geometry value and compares it with a configurable
allowable fraction.
"""

from __future__ import annotations

import csv
import math
from pathlib import Path
from typing import Any

from digitalmodel.common import validate
from digitalmodel.common.limits import within_limit


REPO_ROOT = Path(__file__).resolve().parents[4]


FRACTION_KEYS = ("ovality_fraction", "ovality", "out_of_roundness")
RETURNED_KEY = "returned_values"
_RETURNED_FIELDS = ("max_OD", "min_OD", "out_of_roundness")


def router(cfg: dict) -> dict:
    """Check pipe out-of-roundness and write one CSV row.

    Accepted input domain (each refused with ``ValueError`` otherwise):
    ``nominal_OD`` and ``allowable`` are positive finite real scalars;
    ``max_OD`` and ``min_OD`` are positive finite real scalars with
    ``max_OD >= min_OD``; a fraction (``ovality_fraction``, ``ovality`` or
    ``out_of_roundness``) is a finite real scalar in [0, 2). Booleans, NumPy
    booleans, text, None-as-value for a required field, NaN, infinity,
    complex, timedelta and datetime values are refused (``validate.finite``).
    Contradictory fraction aliases are refused. When diameters and a fraction
    are both supplied they must agree, unless the diameters are exactly the
    ones this router returned (recorded under ``returned_values``) and so are
    not a new measurement.
    """
    settings = cfg.get("pipe_ovality") or {}
    nominal_od = _required_positive_float(settings, "nominal_OD")
    allowable = _optional_positive_float(settings, "allowable", 0.03)
    max_od = _optional_float(settings, "max_OD")
    min_od = _optional_float(settings, "min_OD")
    returned = _returned_values(settings)

    if max_od is not None and min_od is not None and _supplied_fraction(settings, returned) is not None:
        max_od, min_od = _reconcile_fraction(settings, returned, nominal_od, max_od, min_od)
    if max_od is not None or min_od is not None:
        if max_od is None or min_od is None:
            raise ValueError("pipe_ovality requires both max_OD and min_OD")
        out_of_roundness = _out_of_roundness(nominal_od, max_od, min_od)
    else:
        out_of_roundness = _required_ovality_fraction(settings, returned)
        if out_of_roundness >= 2.0:
            raise ValueError("pipe_ovality ovality fraction must be less than 2 (min_OD = D (1 - O/2) > 0)")
        max_od = nominal_od * (1.0 + out_of_roundness / 2.0)
        min_od = nominal_od * (1.0 - out_of_roundness / 2.0)

    row = {
        "nominal_OD": nominal_od,
        "max_OD": max_od,
        "min_OD": min_od,
        "out_of_roundness": out_of_roundness,
        "ovality_percent": out_of_roundness * 100.0,
        "allowable": allowable,
        "passes": within_limit(out_of_roundness, allowable),
    }
    csv_path = _results_csv_path(cfg, settings)
    _write_results_csv(csv_path, row)

    cfg["pipe_ovality"] = {
        **row,
        "results_csv": _display_path(csv_path),
        "output_dir": settings.get("output_dir", "results"),
        RETURNED_KEY: {field: row[field] for field in _RETURNED_FIELDS},
    }
    return cfg


def _out_of_roundness(nominal_od: float, max_od: float, min_od: float) -> float:
    if max_od <= 0.0:
        raise ValueError("pipe_ovality max_OD must be positive")
    if min_od <= 0.0:
        raise ValueError("pipe_ovality min_OD must be positive")
    if max_od < min_od:
        raise ValueError("pipe_ovality max_OD must be greater than or equal to min_OD")
    return (max_od - min_od) / nominal_od


def _returned_values(settings: dict[str, Any]) -> dict[str, float] | None:
    """Return the record of values this router wrote last time, or None.

    The router replaces its input block with its result and records the
    diameters and out-of-roundness it returned under ``returned_values``.
    A field still equal to its recorded value is an unchanged output; a field
    that differs was supplied anew. Without the record (a first run, or a
    block from an older version) every field counts as supplied.
    """
    record = settings.get(RETURNED_KEY)
    if record is None:
        return None
    if not isinstance(record, dict) or set(record) != set(_RETURNED_FIELDS):
        raise ValueError(
            f"pipe_ovality {RETURNED_KEY} must map exactly {', '.join(_RETURNED_FIELDS)}"
        )
    return {field: _number(record[field], f"{RETURNED_KEY}.{field}") for field in _RETURNED_FIELDS}


def _unchanged(settings: dict[str, Any], returned: dict[str, float] | None, field: str) -> bool:
    """True when ``field`` still holds the value this router returned."""
    if returned is None or settings.get(field) is None:
        return False
    return _number(settings[field], field) == returned[field]


def _supplied_fraction(
    settings: dict[str, Any], returned: dict[str, float] | None
) -> tuple[str, float] | None:
    """Return the supplied fraction as ``(key, value)``, or None.

    ``out_of_roundness`` is skipped while it still equals the value this
    router returned (a derived output, not an input) while diameters or
    another fraction are supplied; it counts only when it is the sole source
    left. All remaining aliases must agree; contradictory ones are refused
    rather than ranked.
    """
    supplied = [
        (key, _number(settings[key], key))
        for key in FRACTION_KEYS
        if settings.get(key) is not None
    ]
    has_diameters = settings.get("max_OD") is not None and settings.get("min_OD") is not None
    if (len(supplied) > 1 or has_diameters) and _unchanged(settings, returned, "out_of_roundness"):
        supplied = [item for item in supplied if item[0] != "out_of_roundness"]
    if not supplied:
        return None
    first_key, first = supplied[0]
    for key, value in supplied[1:]:
        if not _same_fraction(first, value):
            raise ValueError(
                f"pipe_ovality {first_key} is {first:.6g} but {key} is {value:.6g}; "
                "supply one fraction or make them agree"
            )
    return supplied[0]


def _reconcile_fraction(
    settings: dict[str, Any],
    returned: dict[str, float] | None,
    nominal_od: float,
    max_od: float,
    min_od: float,
) -> tuple[float | None, float | None]:
    """Return the diameters to use when diameters and a fraction are both given.

    Diameters that agree with the fraction are kept. Diameters that are
    exactly the pair this router returned are not a measurement, so the new
    fraction supersedes them (``None, None``). Any other disagreement means
    supplied diameters conflict with the fraction, which is refused.
    """
    key, fraction = _supplied_fraction(settings, returned)
    from_diameters = _out_of_roundness(nominal_od, max_od, min_od)
    if _same_fraction(from_diameters, fraction):
        return max_od, min_od
    if _unchanged(settings, returned, "max_OD") and _unchanged(settings, returned, "min_OD"):
        return None, None
    raise ValueError(
        f"pipe_ovality max_OD/min_OD give out-of-roundness {from_diameters:.6g} "
        f"but {key} is {fraction:.6g}; supply one or make them agree"
    )


def _same_fraction(first: float, second: float) -> bool:
    return math.isclose(first, second, rel_tol=1e-9, abs_tol=1e-12)


def _required_ovality_fraction(
    settings: dict[str, Any], returned: dict[str, float] | None
) -> float:
    supplied = _supplied_fraction(settings, returned)
    if supplied is None:
        raise ValueError("pipe_ovality requires max_OD/min_OD or ovality_fraction")
    key, value = supplied
    if value < 0.0:
        raise ValueError(f"pipe_ovality {key} must be non-negative")
    return value


def _results_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        output_dir = _config_dir(cfg) / output_dir
    stem = _input_stem(cfg)
    return output_dir / f"{stem}_ovality.csv"


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", "pipe_ovality"))


def _write_results_csv(path: Path, row: dict[str, Any]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(row.keys()))
        writer.writeheader()
        writer.writerow(row)


def _required_positive_float(settings: dict[str, Any], name: str) -> float:
    value = settings.get(name)
    if value is None:
        raise ValueError(f"pipe_ovality {name} is required")
    value = _number(value, name)
    if value <= 0.0:
        raise ValueError(f"pipe_ovality {name} must be positive")
    return value


def _optional_positive_float(
    settings: dict[str, Any],
    name: str,
    default: float,
) -> float:
    value = settings.get(name)
    if value is None:
        return default
    value = _number(value, name)
    if value <= 0.0:
        raise ValueError(f"pipe_ovality {name} must be positive")
    return value


def _optional_float(settings: dict[str, Any], name: str) -> float | None:
    value = settings.get(name)
    if value is None:
        return None
    return _number(value, name)


def _number(value: Any, name: str) -> float:
    """Return a finite real scalar through ``validate.finite``.

    Accepts Python and NumPy real scalars (``np.int32`` included); refuses
    booleans, text, None, NaN, infinity, overflow, complex, timedelta and
    datetime values. Every refusal is a ``ValueError`` naming the field.
    """
    try:
        return validate.finite(f"pipe_ovality {name}", value)
    except (TypeError, ValueError) as exc:
        raise ValueError(f"pipe_ovality {name} must be a finite number") from exc


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)
