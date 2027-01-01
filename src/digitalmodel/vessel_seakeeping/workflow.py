"""Durable workflow: vessel seakeeping operability from motion RAOs + a sea state.

For each degree of freedom (heave, roll, pitch, ...) the motion response
spectrum is formed from the DOF's motion RAO and a parametric wave spectrum
(JONSWAP / Pierson-Moskowitz / Bretschneider) via the standard linear transfer
``S_response(w) = |RAO(w)|^2 * S_wave(w)``; the significant motion amplitude
``s_1/3 = 2*sqrt(m0)`` is compared against an operability criterion across the
sea-state scatter, weighted by occurrence. Each DOF gets an operability
percentage. A sea state is jointly operable only when every DOF meets its
criterion in that state; the vessel passes when the joint operability meets the
required operability (issue #9111). The joint figure is never above the lowest
per-DOF figure, and can fall below it when DOFs fail in different sea states.

This wires the tested ``digitalmodel.hydrodynamics.seakeeping`` engine
(``operability_analysis``, ``compute_response_spectrum``, ``spectral_moments``,
``significant_amplitude``) into a durable workflow rather than reimplementing
it. Reference: PNA Vol III (Motions in Waves); DNV-RP-C205 (wave spectra).
"""

from __future__ import annotations

import csv
from pathlib import Path
from typing import Any

import yaml

from digitalmodel.common.limits import within_limit
from digitalmodel.common.validate import (
    finite_values, in_range, non_negative, non_negative_values, positive,
)

REPO_ROOT = Path(__file__).resolve().parents[3]

_SPECTRA = {"jonswap", "pm", "bretschneider"}
# Factor from a limits file's statistic to the significant amplitude 2*sqrt(m0):
# significant single amplitude = 2 * RMS (Stevens and Parsons 2002, Table 6).
_STATISTIC_FACTOR = {"rms": 2.0, "significant": 1.0}
_DEFAULT_LIMITS = Path(__file__).with_name("motion_limits_nordforsk_1987.yml")


def router(cfg: dict) -> dict:
    """Screen a vessel_seakeeping mapping with positive gamma and required operability in (0, 100] percent.

    Each motion supplies nonnegative RAO magnitudes on the common frequency
    grid and either a positive criterion or a named limit in matching units.
    With motion limits, names must be unique because they identify each source.
    """
    if not isinstance(cfg, dict) or not isinstance(cfg.get("vessel_seakeeping"), dict):
        raise ValueError("configuration must contain a vessel_seakeeping mapping")
    settings = cfg["vessel_seakeeping"]
    vessel = _text(settings.get("vessel", "vessel"), "vessel_seakeeping.vessel")
    spectrum_type = _spectrum_type(settings)
    try:
        gamma = positive("vessel_seakeeping.gamma", settings.get("gamma", 3.3))
        required_operability = in_range(
            "vessel_seakeeping.required_operability_pct", settings.get("required_operability_pct"),
            0, 100, low_inclusive=False,
        )
        rao_freqs = _rao_frequencies(settings)
        scatter = _scatter(settings)
        limits = _motion_limits(cfg, settings)
        dofs = _dofs(settings, len(rao_freqs), limits)
    except TypeError as exc:
        raise ValueError(str(exc)) from exc

    from digitalmodel.hydrodynamics.seakeeping import operability_analysis

    rows: list[dict[str, Any]] = []
    summaries: list[dict[str, Any]] = []
    per_dof_states: list[list[dict[str, Any]]] = []
    for dof in dofs:
        name = dof["name"]
        criterion = dof["criterion"]
        result = operability_analysis(
            rao_freqs,
            dof["rao_amplitude"],
            scatter,
            {name: criterion},
            spectrum_type=spectrum_type,
            gamma=gamma,
        )
        # operability_pct counts a not-evaluated sea state as not operable
        # (lower bound); operability_upper_pct counts it as operable. A
        # requirement between the two bounds is not determined.
        operability_pct = result["operability_pct"]
        operability_upper_pct = result["operability_upper_pct"]
        not_evaluated_pct = result["not_evaluated_pct"]
        reasons = sorted({
            str(s["not_evaluated_reason"])
            for s in result["sea_state_results"]
            if s.get("not_evaluated_reason")
        })
        dof_status = _status(
            required_operability, operability_pct, operability_upper_pct
        )
        per_dof_states.append(result["sea_state_results"])
        for sea_state in result["sea_state_results"]:
            rows.append(
                {
                    "dof": name,
                    "unit": dof["unit"],
                    "hs": sea_state["hs"],
                    "tp": sea_state["tp"],
                    "probability": sea_state["probability"],
                    "significant_amplitude": sea_state["significant_amplitude"],
                    "criterion": criterion,
                    "operable": sea_state["operable"],
                    "not_evaluated_reason": sea_state.get("not_evaluated_reason", ""),
                }
            )
        summaries.append(
            {
                "dof": name,
                "unit": dof["unit"],
                "criterion": criterion,
                "operability_pct": operability_pct,
                "operability_upper_pct": operability_upper_pct,
                "not_evaluated_pct": not_evaluated_pct,
                "not_evaluated_reason": "; ".join(reasons),
                "required_operability_pct": required_operability,
                "passes": within_limit(required_operability, operability_pct),
                "status": dof_status,
            }
        )

    joint = _joint_operability(per_dof_states, scatter, [d["name"] for d in dofs])
    joint_status = _status(
        required_operability, joint["operability_pct"], joint["operability_upper_pct"]
    )
    governing = min(summaries, key=lambda item: item["operability_pct"])
    csv_path = _results_csv_path(cfg, settings)
    summary_path = _summary_csv_path(cfg, settings)
    _write_csv(csv_path, rows)
    _write_csv(summary_path, summaries)

    cfg["vessel_seakeeping"] = {
        "vessel": vessel,
        "spectrum_type": spectrum_type,
        "required_operability_pct": required_operability,
        "governing_dof": governing["dof"],
        "governing_operability_pct": governing["operability_pct"],
        "response_transfer": "S_response(w) = |RAO(w)|^2 * S_wave(w)",
        # Top-level pass/fail: the joint operability, where a sea state counts
        # only when every DOF meets its criterion in it, against the required
        # percentage. Drives the report's mitigation section. Joint bounds that
        # straddle the requirement leave the screen undetermined.
        "joint_operability_pct": joint["operability_pct"],
        "joint_operability_upper_pct": joint["operability_upper_pct"],
        "joint_sea_states": joint["sea_states"],
        "screening_status": joint_status,
        "dofs": summaries,
        "results_csv": _display_path(csv_path),
        "summary_csv": _display_path(summary_path),
    }
    if limits is not None:
        cfg["vessel_seakeeping"]["motion_limits"] = {
            key: limits[key]
            for key in ("file", "source", "statistic", "vessel_class", "operation", "dofs")
        }
    cfg["screening_status"] = cfg["vessel_seakeeping"]["screening_status"]
    return cfg


def _status(required: float, lower_pct: float, upper_pct: float) -> str:
    if within_limit(required, lower_pct):
        return "pass"
    if not within_limit(required, upper_pct):
        return "fail"
    return "not_evaluated"


def _joint_operability(
    per_dof_states: list[list[dict[str, Any]]],
    scatter: list[dict[str, Any]],
    names: list[str],
) -> dict[str, Any]:
    """Probability-weighted share of sea states where every DOF is operable.

    A sea state is operable when every DOF is, not operable when any DOF is
    not, and not evaluated otherwise. ``operability_pct`` counts not-evaluated
    states as not operable (lower bound); ``operability_upper_pct`` as operable.
    """
    total = operable = upper = 0.0
    states = []
    for index, sea_state in enumerate(scatter):
        probability = sea_state["probability"]
        flags = [dof_states[index]["operable"] for dof_states in per_dof_states]
        failing = [n for n, f in zip(names, flags, strict=True) if f is not None and not f]
        if failing:
            verdict = False
        elif any(f is None for f in flags):
            verdict = None
        else:
            verdict = True
        total += probability
        operable += probability if verdict is True else 0.0
        upper += probability if verdict is not False else 0.0
        states.append({"hs": sea_state["hs"], "tp": sea_state["tp"],
                       "probability": probability, "operable": verdict,
                       "failing_dofs": failing})
    return {
        "operability_pct": operable / total * 100.0,
        "operability_upper_pct": upper / total * 100.0,
        "sea_states": states,
    }


def _spectrum_type(settings: dict[str, Any]) -> str:
    kind = str(settings.get("spectrum_type", "jonswap")).strip().lower()
    if kind not in _SPECTRA:
        raise ValueError(
            f"vessel_seakeeping spectrum_type must be one of {sorted(_SPECTRA)}; got {kind!r}"
        )
    return kind


def _rao_frequencies(settings: dict[str, Any]) -> Any:
    """Require a list of at least two strictly increasing positive frequencies."""
    freqs = settings.get("rao_frequency_rad_s")
    if not isinstance(freqs, list) or len(freqs) < 2:
        raise ValueError(
            "vessel_seakeeping rao_frequency_rad_s must be a list of >=2 values"
        )
    values = finite_values("vessel_seakeeping.rao_frequency_rad_s", freqs)
    if values.ndim != 1 or (values[1:] <= values[:-1]).any():
        raise ValueError(
            "vessel_seakeeping rao_frequency_rad_s must be strictly increasing"
        )
    if values[0] <= 0.0:
        raise ValueError("vessel_seakeeping rao_frequency_rad_s must be positive")
    return values


def _scatter(settings: dict[str, Any]) -> list[dict[str, Any]]:
    """Require positive Hs and Tp and nonnegative weights with positive total."""
    sea_states = settings.get("sea_states")
    if not isinstance(sea_states, list) or not sea_states:
        raise ValueError("vessel_seakeeping sea_states must be a non-empty list")
    scatter = []
    for index, entry in enumerate(sea_states):
        if not isinstance(entry, dict):
            raise ValueError(f"sea_states[{index}] must be a mapping")
        hs = positive("sea_state.hs", entry.get("hs"))
        tp = positive("sea_state.tp", entry.get("tp"))
        prob = non_negative("sea_state.probability", entry.get("probability", 1.0))
        scatter.append({"hs": hs, "tp": tp, "probability": prob})
    positive("sea_state.probability sum", sum(e["probability"] for e in scatter))
    return scatter


def _text(value: Any, label: str) -> str:
    if not isinstance(value, str) or not value.strip():
        raise ValueError(f"{label} must be non-empty text, got {value!r}")
    return value.strip()


class _LimitsLoader(yaml.SafeLoader):
    """SafeLoader for limits files: refuses duplicate keys and base-60 numbers.

    YAML 1.2.2 section 3.2.1.1 requires unique mapping keys; PyYAML keeps the
    last duplicate silently. PyYAML follows YAML 1.1, whose int and float forms
    include base 60, so a plain ``12:30`` would load as 750.
    """

    def construct_mapping(self, node, deep=False):
        seen = set()
        for key_node, _ in node.value:
            key = self.construct_object(key_node, deep=deep)
            if key in seen:
                raise ValueError(f"duplicate key {key!r} in motion limits file")
            seen.add(key)
        return super().construct_mapping(node, deep=deep)

    def construct_yaml_int(self, node):
        _refuse_base60(node)
        return super().construct_yaml_int(node)

    def construct_yaml_float(self, node):
        _refuse_base60(node)
        return super().construct_yaml_float(node)


def _refuse_base60(node: Any) -> None:
    if ":" in str(node.value):
        raise ValueError(f"time-formatted number {node.value!r} in motion limits file")


_LimitsLoader.add_constructor("tag:yaml.org,2002:int", _LimitsLoader.construct_yaml_int)
_LimitsLoader.add_constructor("tag:yaml.org,2002:float", _LimitsLoader.construct_yaml_float)


def _motion_limits(cfg: dict, settings: dict[str, Any]) -> dict[str, Any] | None:
    """Select a named class and operation, optionally from a nonempty file path."""
    if "motion_limits" not in settings:
        return None
    spec = settings["motion_limits"]
    if not isinstance(spec, dict):
        raise ValueError("vessel_seakeeping motion_limits must be a mapping")
    vessel_class = _text(spec.get("vessel_class"), "motion_limits.vessel_class")
    operation = _text(spec.get("operation"), "motion_limits.operation")
    path = _DEFAULT_LIMITS
    if "file" in spec:
        path = Path(_text(spec["file"], "motion_limits.file"))
        if not path.is_absolute():
            path = _config_dir(cfg) / path
    data = yaml.load(path.read_text(encoding="utf-8"), Loader=_LimitsLoader)  # nosec B506
    if not isinstance(data, dict):
        raise ValueError(f"motion limits file {path.name} must be a mapping")
    source = _text(data.get("source"), f"motion limits file {path.name} source")
    statistic = data.get("statistic")
    if statistic not in _STATISTIC_FACTOR:
        raise ValueError(
            f"motion limits statistic must be one of {sorted(_STATISTIC_FACTOR)}; "
            f"got {statistic!r}"
        )
    classes = data.get("vessel_classes")
    if not isinstance(classes, dict) or vessel_class not in classes:
        raise ValueError(f"unknown motion_limits.vessel_class {vessel_class!r} in {path.name}")
    operations = classes[vessel_class]
    if not isinstance(operations, dict) or operation not in operations:
        raise ValueError(f"unknown motion_limits.operation {operation!r} for {vessel_class!r}")
    axes = operations[operation]
    if not isinstance(axes, dict):
        raise ValueError(f"motion limits {vessel_class}/{operation} must map axis names")
    return {
        "file": _display_path(path), "source": source, "statistic": statistic,
        "vessel_class": vessel_class, "operation": operation, "axes": axes, "dofs": {},
    }


def _criterion(dof: dict[str, Any], name: str, unit: str, limits: dict | None) -> float:
    """Accept one positive criterion or a named, unit-matched positive limit."""
    label = f"dof {name!r}"
    if "limit" not in dof:
        if "criterion" not in dof:
            raise ValueError(f"{label} criterion is required")
        return positive(f"{label} criterion", dof["criterion"])
    if "criterion" in dof:
        raise ValueError(f"{label} sets both criterion and limit")
    axis = _text(dof["limit"], f"{label} limit")
    if limits is None:
        raise ValueError(f"{label} limit {axis!r} needs a vessel_seakeeping motion_limits block")
    entry = limits["axes"].get(axis)
    if not isinstance(entry, dict):
        raise ValueError(f"unknown {label} limit axis {axis!r}; have {sorted(limits['axes'])}")
    limit_unit = _text(entry.get("unit"), f"motion limit {axis} unit")
    if unit != limit_unit:
        raise ValueError(f"{label} unit {unit!r} does not match limit {axis} unit {limit_unit!r}")
    value = positive(f"motion limit {axis} value", entry.get("value"))
    limits["dofs"][name] = {
        "axis": axis, "value": value, "unit": limit_unit, "statistic": limits["statistic"]}
    return _STATISTIC_FACTOR[limits["statistic"]] * value


def _dofs(
    settings: dict[str, Any], n_freqs: int, limits: dict[str, Any] | None = None
) -> list[dict[str, Any]]:
    dofs = settings.get("dofs")
    if not isinstance(dofs, list) or not dofs:
        raise ValueError("vessel_seakeeping dofs must be a non-empty list")
    parsed = []
    names = set()
    for index, dof in enumerate(dofs):
        if not isinstance(dof, dict):
            raise ValueError(f"dofs[{index}] must be a mapping")
        if not isinstance(dof.get("name"), str):
            raise ValueError("each vessel_seakeeping dof needs a name")
        name = dof["name"].strip()
        if not name:
            raise ValueError("each vessel_seakeeping dof needs a name")
        if limits is not None and name in names:
            raise ValueError(f"duplicate motion name {name!r} in vessel_seakeeping dofs")
        names.add(name)
        amplitude = dof.get("rao_amplitude")
        if not isinstance(amplitude, list) or len(amplitude) != n_freqs:
            raise ValueError(
                f"dof {name!r} rao_amplitude must be a list matching rao_frequency_rad_s "
                f"(length {n_freqs})"
            )
        rao = non_negative_values(f"dof {name!r} rao_amplitude", amplitude)
        unit = dof.get("unit", "")
        if not isinstance(unit, str):
            raise ValueError(f"dof {name!r} unit must be text, got {unit!r}")
        unit = unit.strip()
        parsed.append(
            {
                "name": name,
                "rao_amplitude": rao,
                "criterion": _criterion(dof, name, unit, limits),
                "unit": unit,
            }
        )
    return parsed


def _results_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    return _output_dir(cfg, settings) / f"{_input_stem(cfg)}_vessel_seakeeping.csv"


def _summary_csv_path(cfg: dict, settings: dict[str, Any]) -> Path:
    return (
        _output_dir(cfg, settings) / f"{_input_stem(cfg)}_vessel_seakeeping_summary.csv"
    )


def _output_dir(cfg: dict, settings: dict[str, Any]) -> Path:
    output_dir = Path(settings.get("output_dir", "results"))
    if not output_dir.is_absolute():
        output_dir = _config_dir(cfg) / output_dir
    return output_dir


def _config_dir(cfg: dict) -> Path:
    if cfg.get("_config_dir_path"):
        return Path(cfg["_config_dir_path"])
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).parent
    return Path.cwd()


def _input_stem(cfg: dict) -> str:
    if cfg.get("_config_file_path"):
        return Path(cfg["_config_file_path"]).stem
    return str(cfg.get("basename", "vessel_seakeeping"))


def _write_csv(path: Path, rows: list[dict[str, Any]]) -> None:
    if not rows:
        raise ValueError("vessel_seakeeping cannot write empty results")
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0].keys()))
        writer.writeheader()
        writer.writerows(rows)


def _display_path(path: Path) -> str:
    resolved = path.resolve()
    try:
        return str(resolved.relative_to(REPO_ROOT.resolve()))
    except ValueError:
        return str(resolved)
