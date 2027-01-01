"""UV-workflow router for offline riser and mooring code checks."""

from __future__ import annotations

import csv
import re
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.common.validate import finite_values, non_negative, positive
from digitalmodel.common.workflow_inputs import refuse_unknown_keys
from digitalmodel.orcaflex.code_check_engine import (
    APIRP2RDInput,
    APIRP2SKInput,
    CodeStandard,
    DNVOSF201Input,
    check_api_rp_2rd,
    check_dnv_os_f201,
    check_mooring_api_2sk,
)


REPO_ROOT = Path(__file__).resolve().parents[3]

TENSION_ALIASES = ("effective_tension_kN", "effective_tension", "tensions_kN", "tension_kN")
MOMENT_ALIASES = ("bending_moment_kNm", "bending_moment", "bending_moments_kNm", "moment_kNm")
STATION_ALIASES = ("arc_lengths", "arc_length_m")
API_PRESSURE_ALIASES = ("pressure_diff_MPa", "pressure_diff", "pressures_MPa", "pressure_MPa")
DNV_EXTERNAL_ALIASES = ("external_pressure_MPa", "external_pressure", "pressure_external_MPa")
DNV_INTERNAL_ALIASES = ("internal_pressure_MPa", "internal_pressure", "pressure_internal_MPa")
MOORING_TENSION_ALIASES = ("max_tension_kN", "maximum_tension_kN", "tension_kN")

# Fields that decide the verdict. A missing one would otherwise be replaced by
# the engine model's demonstration default (#3280 C01).
API_RP_2RD_REQUIRED = ("outer_diameter", "wall_thickness", "smys", "design_factor")
DNV_OS_F201_REQUIRED = (
    "outer_diameter", "wall_thickness", "smys", "smts", "safety_class", "fab_factor",
)
API_RP_2SK_REQUIRED = ("mbl_kN",)
# Keys of the code_check block; the inputs block is checked per code (#5415).
CODE_CHECK_KEYS = ("code", "inputs", "output_dir")


def router(cfg: dict) -> dict:
    settings = cfg.get("code_check") or {}
    refuse_unknown_keys("code_check", settings, CODE_CHECK_KEYS)
    inputs = _inputs(settings)
    code = _code_standard(settings.get("code"))
    rows, not_evaluated, unused_inputs = _run_check(code, inputs)
    criterion_pass = all(bool(row["pass"]) for row in rows)
    csv_path = _results_csv_path(cfg, settings)
    _write_results_csv(csv_path, rows)

    governing = max(rows, key=lambda row: float(row["utilisation"]))
    if not criterion_pass:
        status = "fail"
    elif not_evaluated:
        status = "not_evaluated"
    else:
        status = "pass"
    cfg["code_check"] = {
        "code": code.value,
        "points": len(rows),
        "governing_utilisation": float(governing["utilisation"]),
        # Clearance is issued only when every supplied demand was evaluated.
        "pass": status == "pass",
        "status": status,
        "not_evaluated": not_evaluated,
        "unused_inputs": unused_inputs,
        "governing_result": _strip_code(governing),
        "results": [_strip_code(row) for row in rows],
        "results_csv": _display_path(csv_path),
    }
    return cfg


CheckOutput = tuple[list[dict[str, Any]], list[str], dict[str, str]]


def _run_check(code: CodeStandard, inputs: dict[str, Any]) -> CheckOutput:
    if code == CodeStandard.API_RP_2RD:
        return _run_api_rp_2rd(inputs)
    if code == CodeStandard.DNV_OS_F201:
        return _run_dnv_os_f201(inputs)
    if code == CodeStandard.API_RP_2SK:
        return _run_api_rp_2sk(inputs)
    raise ValueError(f"Unsupported code_check code: {code}")


def _run_api_rp_2rd(inputs: dict[str, Any]) -> CheckOutput:
    """Check a mapping of positive finite pipe scalars and finite station data.

    Diameter and thickness are in metres, strengths in Pa. The pipe model
    limits design and temperature factors to (0, 1] and requires a positive
    bore. Tension (kN), moment (kN.m) and optional pressure (MPa) each take
    one real value or one per station (m).
    """
    _require_known_inputs(
        CodeStandard.API_RP_2RD, inputs, APIRP2RDInput,
        STATION_ALIASES + TENSION_ALIASES + MOMENT_ALIASES + API_PRESSURE_ALIASES,
    )
    _require_fields(CodeStandard.API_RP_2RD, inputs, API_RP_2RD_REQUIRED)
    # Check the raw scalars before the model can convert True to a factor of 1.
    fields = _model_input_fields(APIRP2RDInput, inputs)
    pipe = APIRP2RDInput(**{
        name: positive(f"code_check inputs.{name}", value) for name, value in fields.items()
    })
    arc_lengths = _required_array(inputs, STATION_ALIASES)
    tensions = _required_array_like(
        inputs, TENSION_ALIASES, len(arc_lengths), "effective_tension_kN"
    )
    moments = _required_array_like(
        inputs, MOMENT_ALIASES, len(arc_lengths), "bending_moment_kNm"
    )
    pressures = _optional_array_like(inputs, API_PRESSURE_ALIASES, len(arc_lengths))
    # The engine refuses nonzero pressure, so it is echoed here and listed as
    # not evaluated; an omitted pressure is not reported as zero (#3280 C03).
    results = check_api_rp_2rd(pipe, arc_lengths, tensions, moments)
    rows = _result_rows(CodeStandard.API_RP_2RD, results)
    for i, row in enumerate(rows):
        row["pressure_diff_MPa"] = None if pressures is None else float(pressures[i])
    not_evaluated = _unevaluated_pressure(
        CodeStandard.API_RP_2RD, {"pressure_diff_MPa": pressures}
    )
    unused = {}
    if "smts" in inputs:
        unused["smts"] = (
            "recorded only; the API RP 2RD tension-bending check is yield based"
        )
    return rows, not_evaluated, unused


def _run_dnv_os_f201(inputs: dict[str, Any]) -> CheckOutput:
    """Check positive finite pipe dimensions (m), strengths (Pa) and factors.

    Safety class is low, normal or high. Fabrication is in (0, 1], material
    is at least one and condition must equal one. Stations (m) are finite.
    Tension (kN), moment (kN.m) and optional pressures (MPa) each take one
    finite real value or one per station.
    """
    _require_known_inputs(
        CodeStandard.DNV_OS_F201, inputs, DNVOSF201Input,
        STATION_ALIASES + TENSION_ALIASES + MOMENT_ALIASES
        + DNV_EXTERNAL_ALIASES + DNV_INTERNAL_ALIASES,
    )
    _require_fields(CodeStandard.DNV_OS_F201, inputs, DNV_OS_F201_REQUIRED)
    fields = _model_input_fields(DNVOSF201Input, inputs)
    safety_class = fields.pop("safety_class")
    pipe = DNVOSF201Input(safety_class=safety_class, **{
        name: positive(f"code_check inputs.{name}", value) for name, value in fields.items()
    })
    arc_lengths = _required_array(inputs, STATION_ALIASES)
    tensions = _required_array_like(
        inputs, TENSION_ALIASES, len(arc_lengths), "effective_tension_kN"
    )
    moments = _required_array_like(
        inputs, MOMENT_ALIASES, len(arc_lengths), "bending_moment_kNm"
    )
    external_pressure = _optional_array_like(
        inputs, DNV_EXTERNAL_ALIASES, len(arc_lengths)
    )
    internal_pressure = _optional_array_like(
        inputs, DNV_INTERNAL_ALIASES, len(arc_lengths)
    )
    # The engine refuses nonzero pressure; it is listed as not evaluated below.
    results = check_dnv_os_f201(pipe, arc_lengths, tensions, moments)
    rows = _result_rows(CodeStandard.DNV_OS_F201, results)
    not_evaluated = _unevaluated_pressure(
        CodeStandard.DNV_OS_F201,
        {
            "external_pressure_MPa": external_pressure,
            "internal_pressure_MPa": internal_pressure,
        },
    )
    return rows, not_evaluated, {}


def _run_api_rp_2sk(inputs: dict[str, Any]) -> CheckOutput:
    _require_known_inputs(
        CodeStandard.API_RP_2SK, inputs, APIRP2SKInput,
        MOORING_TENSION_ALIASES + ("line_name", "unloaded_case_confirmed"),
    )
    _require_fields(CodeStandard.API_RP_2SK, inputs, API_RP_2SK_REQUIRED)
    line = APIRP2SKInput(**_model_input_fields(APIRP2SKInput, inputs))
    line_name = str(inputs.get("line_name", "Line-1"))
    max_tension_kN = _required_tension(inputs)
    if max_tension_kN == 0.0 and inputs.get("unloaded_case_confirmed") is not True:
        # A zero demand gives an infinite safety factor; accept it only for a
        # case stated to be unloaded, not for a missing load (#3280 C05).
        raise ValueError(
            "code_check inputs.max_tension_kN is zero; set "
            "unloaded_case_confirmed: true if the line is unloaded in this case"
        )
    result = check_mooring_api_2sk(
        line_name=line_name,
        max_tension_kN=max_tension_kN,
        mbl_kN=line.mbl_kN,
        condition=line.condition,
    )
    return _result_rows(CodeStandard.API_RP_2SK, [result]), [], {}


def _inputs(settings: dict[str, Any]) -> dict[str, Any]:
    inputs = settings.get("inputs")
    if not isinstance(inputs, dict):
        raise ValueError("code_check inputs must be a mapping")
    return inputs


def _code_standard(raw_code: Any) -> CodeStandard:
    if raw_code is None or str(raw_code).strip() == "":
        raise ValueError("code_check code is required")
    normalized = re.sub(r"[^A-Z0-9]+", "_", str(raw_code).strip().upper()).strip("_")
    aliases = {
        "API_2RD": "API_RP_2RD",
        "APIRP2RD": "API_RP_2RD",
        "API_RP2RD": "API_RP_2RD",
        "DNV_F201": "DNV_OS_F201",
        "DNVOSF201": "DNV_OS_F201",
        "DNV_OSF201": "DNV_OS_F201",
        "API_2SK": "API_RP_2SK",
        "APIRP2SK": "API_RP_2SK",
        "API_RP2SK": "API_RP_2SK",
    }
    normalized = aliases.get(normalized, normalized)
    try:
        return CodeStandard(normalized)
    except ValueError as exc:
        raise ValueError(f"Unsupported code_check code: {raw_code}") from exc


def _model_input_fields(model_type: Any, inputs: dict[str, Any]) -> dict[str, Any]:
    fields = getattr(model_type, "model_fields", getattr(model_type, "__fields__", {}))
    return {name: inputs[name] for name in fields if name in inputs}


def _require_known_inputs(
    code: CodeStandard,
    inputs: dict[str, Any],
    model_type: Any,
    extra: tuple[str, ...],
) -> None:
    """Reject keys the route does not read, such as a misspelt field (#3280 C01)."""
    fields = getattr(model_type, "model_fields", getattr(model_type, "__fields__", {}))
    known = set(fields) | set(extra)
    unknown = sorted(str(key) for key in inputs if key not in known)
    if unknown:
        raise ValueError(
            f"code_check inputs not used by {code.value}: {', '.join(unknown)}"
        )


def _require_fields(
    code: CodeStandard, inputs: dict[str, Any], names: tuple[str, ...]
) -> None:
    """Require verdict-deciding fields instead of the model's demonstration defaults."""
    missing = [name for name in names if inputs.get(name) is None]
    if missing:
        raise ValueError(
            f"code_check inputs required by {code.value}: {', '.join(missing)}"
        )


def _unevaluated_pressure(
    code: CodeStandard, pressures: dict[str, np.ndarray | None]
) -> list[str]:
    """Nonzero pressure is supplied but takes no part in the utilisation (#3280 C03)."""
    return [
        f"{name}: nonzero pressure is not part of the {code.value} "
        "tension-bending utilisation; the pressure check is not evaluated"
        for name, values in pressures.items()
        if values is not None and np.any(values != 0.0)
    ]


def _required_array(inputs: dict[str, Any], aliases: tuple[str, ...]) -> np.ndarray:
    value = _unique_value(inputs, aliases)
    if value is None:
        raise ValueError(f"code_check inputs.{aliases[0]} is required")
    values = _float_array(value, aliases[0])
    if len(values) == 0:
        raise ValueError(f"code_check inputs.{aliases[0]} must not be empty")
    return values


def _required_array_like(
    inputs: dict[str, Any],
    aliases: tuple[str, ...],
    size: int,
    display_name: str,
) -> np.ndarray:
    value = _unique_value(inputs, aliases)
    if value is None:
        raise ValueError(f"code_check inputs.{display_name} is required")
    return _array_like(value, size, display_name)


def _optional_array_like(
    inputs: dict[str, Any],
    aliases: tuple[str, ...],
    size: int,
) -> np.ndarray | None:
    value = _unique_value(inputs, aliases)
    if value is None:
        return None
    return _array_like(value, size, aliases[0])


def _array_like(value: Any, size: int, display_name: str) -> np.ndarray:
    values = _float_array(value, display_name)
    if len(values) == 1 and size != 1:
        values = np.repeat(values[0], size)
    if len(values) != size:
        raise ValueError(
            f"code_check inputs.{display_name} length must be 1 or match arc_lengths"
        )
    return values


def _float_array(value: Any, display_name: str) -> np.ndarray:
    """Return a one-dimensional array of finite real numbers.

    Accepts a real scalar, a list or tuple of real numbers or a numeric array.
    ``finite_values`` refuses booleans, NumPy booleans, masked entries, NaN,
    infinity, None, time values, complex values and text before the float cast,
    so ``False`` cannot become a 0 kN demand.
    """
    if not isinstance(value, (np.ndarray, list, tuple)):
        value = [value]
    values = finite_values(f"code_check inputs.{display_name}", value)
    if values.ndim != 1:
        raise ValueError(f"code_check inputs.{display_name} must be one-dimensional")
    return values


def _required_tension(inputs: dict[str, Any]) -> float:
    """Require a single finite nonnegative real mooring demand in kN."""
    value = _unique_value(inputs, MOORING_TENSION_ALIASES)
    if value is None:
        raise ValueError("code_check inputs.max_tension_kN is required")
    try:
        return non_negative("code_check inputs.max_tension_kN", value)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc


def _unique_value(inputs: dict[str, Any], aliases: tuple[str, ...]) -> Any:
    """Read at most one spelling of a load or station field from merged inputs.

    The caller validates the raw scalar or array in its own units. Only an
    absent key can omit an optional input.
    """
    supplied = [name for name in aliases if name in inputs]
    if not supplied:
        return None
    if len(supplied) > 1:
        raise ValueError(f"Conflicting code_check inputs: {', '.join(supplied)}")
    name = supplied[0]
    if inputs[name] is None:
        raise ValueError(f"code_check inputs.{name} cannot be null")
    return inputs[name]


def _result_rows(code: CodeStandard, results: list[Any]) -> list[dict[str, Any]]:
    rows = []
    for result in results:
        row = _model_dump(result)
        row = {"code": code.value, **row}
        rows.append(row)
    if not rows:
        raise ValueError(f"code_check {code.value} returned no results")
    return rows


def _model_dump(model: Any) -> dict[str, Any]:
    if hasattr(model, "model_dump"):
        return model.model_dump(by_alias=True)
    return model.dict(by_alias=True)


def _strip_code(row: dict[str, Any]) -> dict[str, Any]:
    return {key: value for key, value in row.items() if key != "code"}


def _results_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        output_dir = _config_dir(cfg) / output_dir
    stem = _input_stem(cfg)
    return output_dir / f"{stem}_code_check.csv"


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", "code_check"))


def _write_results_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    fieldnames = list(rows[0].keys())
    for row in rows[1:]:
        for key in row:
            if key not in fieldnames:
                fieldnames.append(key)
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=fieldnames)
        writer.writeheader()
        writer.writerows(rows)


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)
