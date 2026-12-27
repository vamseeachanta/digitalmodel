# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Run the hanging-monopile example from its YAML file.

Usage::

    python -m digitalmodel.marine_ops.installation.hanging_monopile_report input.yml

Writes tables, figures and a summary to ``results`` beside the input. The exit code is
1 when an independent check fails.
"""

from __future__ import annotations

import argparse
import csv
import json
from pathlib import Path
from typing import Any

import numpy as np

from digitalmodel.marine_ops.installation.hanging_monopile import (
    System,
    jonswap,
    natural_modes,
    response,
    standard_deviation,
    wave_field,
)
from digitalmodel.marine_ops.installation.hanging_monopile_checks import run_checks
from digitalmodel.marine_ops.installation.hanging_monopile_lowering import (
    lowering_profile,
    simulate,
    time_near_resonance,
)

_TABLES = {"pile", "crane", "jackup", "site", "model", "sweep", "waves", "rao_tip_depths_m",
           "check_tip_depths_m", "sensitivity", "lowering"}
_SERIES = ("#257de0", "#f47230", "#00b894")
_INK, _MUTED, _GRID = "#191919", "#666666", "#e4e4e4"


def sweep_depths(segments: list[dict]) -> np.ndarray:
    """Tip depths from ``{start_m, stop_m, step_m}`` segments, without repeats."""
    depths: list[float] = []
    for part in segments:
        start, stop, step = (float(part[key]) for key in ("start_m", "stop_m", "step_m"))
        if not (np.isfinite([start, stop, step]).all() and start >= 0.0):
            raise ValueError("a sweep segment needs finite depths with start_m >= 0")
        if step <= 0.0 or stop < start:
            raise ValueError("a sweep segment needs a positive step and stop >= start")
        count = round((stop - start) / step)
        if abs(start + count * step - stop) > 1e-6:
            raise ValueError("a sweep segment must be a whole number of steps")
        depths.extend(np.linspace(start, stop, count + 1))
    return np.unique(np.round(depths, 9))


def _sea_labels(seas):
    """Keep existing column names when the formatted periods are distinct."""
    labels = [f"tp{sea['tp_s']:g}" for sea in seas]
    return [label if labels.count(label) == 1 else f"{label}_hs{sea['hs_m']:g}_case{i+1}"
            for i, (label, sea) in enumerate(zip(labels, seas))]


def calculate(config: dict[str, Any]) -> dict[str, Any]:
    """Run the sweep, the transfer functions, the checks and the lowering."""
    unknown = sorted(set(config) - _TABLES)
    if unknown:
        raise ValueError(f"Unknown input tables: {unknown}")
    system = System.from_mapping(config)
    waves = config["waves"]
    omega = np.linspace(*(float(waves["frequency"][key]) for key in ("start_rad_s", "stop_rad_s")),
                        int(waves["frequency"]["count"]))
    field = wave_field(system, omega)
    seas = [{"hs_m": float(sea["hs_m"]), "tp_s": float(sea["tp_s"]),
             "gamma": float(sea.get("gamma", 3.3))} for sea in waves["sea_states"]]
    spectra = [jonswap(omega, **sea) for sea in seas]
    labels = _sea_labels(seas)

    rows = []
    for depth in sweep_depths(config["sweep"]):
        modes = natural_modes(system, depth)
        result = response(system, modes.place, field)
        row = {
            "tip_depth_m": modes.place.tip_depth_m,
            "penetration_m": modes.place.penetration_m,
            "hook_load_MN": modes.place.hook_load_N / 1e6,
            "pile_alone_s": float(modes.pile_alone_s[0]),
            "jackup_alone_s": modes.jackup_alone_s,
        }
        for i in range(3):
            row[f"mode_{i + 1}_s"] = float(modes.coupled_s[i])
        for i in range(3):
            row[f"mode_{i + 1}_hull_share"] = float(modes.jackup_share[i])
        row["coupling"] = modes.coupling
        for label, spectrum in zip(labels, spectra):
            for name, transfer in (("gripper", result.gripper_force_N_m), ("base_shear", result.base_shear_N_m)):
                row[f"{name}_sig_{label}_MN"] = 2.0 * standard_deviation(transfer, spectrum, omega) / 1e6
        rows.append(row)

    raos = []
    for depth in config["rao_tip_depths_m"]:
        modes = natural_modes(system, float(depth))
        result = response(system, modes.place, field)
        raos.append({"tip_depth_m": modes.place.tip_depth_m, "penetration_m": modes.place.penetration_m,
                     "omega_rad_s": omega, "gripper_MN_m": np.abs(result.gripper_force_N_m) / 1e6,
                     "base_shear_MN_m": np.abs(result.base_shear_N_m) / 1e6})
    output = {"system": system, "seas": seas, "rows": rows, "raos": raos,
              "checks": run_checks(system, [float(value) for value in config["check_tip_depths_m"]])}
    if "sensitivity" in config:
        output["sensitivity"] = _sensitivity(config)
    if "lowering" in config:
        output["lowering"] = _lowering(system, config["lowering"])
    return output


def _sensitivity(config: dict[str, Any]) -> list[dict]:
    """Repeat the hanging part of the sweep with one input scaled at a time."""
    water = float(config["site"]["water_depth_m"])
    depths = [depth for depth in sweep_depths(config["sweep"]) if depth <= water]
    rows = []
    for case in [{"name": "base case"}, *config["sensitivity"]]:
        tables = {name: dict(config[name]) for name in ("pile", "crane", "jackup", "site", "model") if name in config}
        if "key" in case:
            tables[case["table"]][case["key"]] *= float(case["factor"])
        system = System.from_mapping(tables)
        modes = [natural_modes(system, depth) for depth in depths]
        strongest = max(modes, key=lambda item: item.coupling)
        rows.append({
            "case": case["name"], "jackup_alone_s": strongest.jackup_alone_s,
            "pile_alone_first_s": float(modes[0].pile_alone_s[0]),
            "pile_alone_at_seabed_s": float(natural_modes(system, system.site.water_depth_m).pile_alone_s[0]),
            "strongest_coupling": strongest.coupling, "at_tip_depth_m": strongest.place.tip_depth_m,
            "coupling_above_half_until_m": max(
                (item.place.tip_depth_m for item in modes if item.coupling >= 0.5), default=None),
        })
    return rows


def _lowering(system: System, settings: dict[str, Any]) -> dict[str, Any]:
    time, depth = lowering_profile(settings["stages"], float(settings["step_s"]))
    sea = {key: float(value) for key, value in settings["sea_state"].items()}
    seeds = [int(seed) for seed in settings["seeds"]]
    run = simulate(system, time, depth, **sea, seeds=seeds)
    size = np.abs(run.gripper_force_N)
    window = max(1, round(60.0 / float(settings["step_s"])))
    ones = np.ones(window)
    squares = np.convolve(np.mean(run.gripper_force_N**2, axis=1), ones, "same")
    variance = squares / np.convolve(np.ones(time.size), ones, "same")
    band = float(settings["resonance_band"])
    return {"run": run, "sea_state": sea, "resonance_band": band, "duration_s": float(time[-1]),
            "near_resonance": time_near_resonance(run, sea["tp_s"], band), "seeds": seeds,
            "gripper_std_N": np.sqrt(variance),
            "gripper_peak_MN": [float(value / 1e6) for value in size.max(axis=0)],
            "tip_depth_at_peak_m": [float(depth[i]) for i in size.argmax(axis=0)]}


def summarise(output: dict[str, Any]) -> dict[str, Any]:
    """Headline numbers for the JSON file and the console."""
    rows, system = output["rows"], output["system"]
    afloat = [row for row in rows if row["penetration_m"] == 0.0]
    strongest = max(afloat, key=lambda row: row["coupling"])
    summary = {
        "method": "planar three-freedom frequency-domain model",
        "engineering_use_allowed": False,
        "pile_wall_thickness_mm": system.pile.wall_thickness_m * 1e3,
        "jackup_alone_s": rows[0]["jackup_alone_s"],
        "pile_alone_s": {"first": rows[0]["pile_alone_s"], "at_seabed": float(natural_modes(system, system.site.water_depth_m).pile_alone_s[0]),
                         "last": rows[-1]["pile_alone_s"]},
        "strongest_coupling": {key: strongest[key] for key in ("tip_depth_m", "coupling", "mode_1_s", "mode_2_s")},
        "strongly_coupled_tip_depths_m": [row["tip_depth_m"] for row in rows if row["coupling"] >= 0.5],
        "largest_response": {
            key: {"value": max(row[key] for row in rows),
                  "tip_depth_m": max(rows, key=lambda row: row[key])["tip_depth_m"]}
            for key in rows[0] if key.endswith("_MN") and "_sig_" in key},
        "checks_passed": all(row["passed"] for row in output["checks"]),
        "checks_failed": [row for row in output["checks"] if not row["passed"]],
    }
    if "lowering" in output:
        summary["lowering"] = {key: output["lowering"][key] for key in
                               ("sea_state", "duration_s", "resonance_band", "near_resonance", "seeds",
                                "gripper_peak_MN", "tip_depth_at_peak_m")}
    return summary


def _write_csv(path: Path, rows: list[dict]) -> None:
    with path.open("w", encoding="utf-8", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        for row in rows:
            writer.writerow({key: f"{value:.6g}" if isinstance(value, float) else value
                             for key, value in row.items()})


def _axes(figure, count: int, **kwargs):
    axes = np.atleast_1d(figure.subplots(count, 1, **kwargs))
    for axis in axes:
        axis.grid(color=_GRID, linewidth=0.8)
        axis.set_axisbelow(True)
        axis.tick_params(colors=_MUTED, length=0)
        axis.yaxis.label.set_color(_INK)
        for name, spine in axis.spines.items():
            spine.set_visible(name == "bottom")
            spine.set_color(_GRID)
    return axes


def _figure(height: float):
    from matplotlib.backends.backend_agg import FigureCanvasAgg
    from matplotlib.figure import Figure

    figure = Figure(figsize=(9.0, height), dpi=110, facecolor="white", layout="constrained")
    FigureCanvasAgg(figure)
    return figure


def _title(axis, text: str) -> None:
    axis.set_title(text, loc="left", fontsize=10.5, color=_INK)


def _legend(axis, **kwargs) -> None:
    axis.legend(frameon=False, fontsize=8.5, labelcolor=_INK, **kwargs)


def _seabed(axis, depth: float, label: bool = False) -> None:
    axis.axvline(depth, color=_MUTED, linewidth=1.2, dashes=(5, 3))
    if label:
        axis.annotate(f"seabed, {depth:g} m", (depth, 1.0), xycoords=("data", "axes fraction"), xytext=(5, -11),
                      textcoords="offset points", fontsize=8.5, color=_MUTED)


def plot_sweep(output: dict[str, Any], path: Path) -> None:
    """Periods, coupling and significant forces against tip depth."""
    rows, water = output["rows"], output["system"].site.water_depth_m
    column = lambda name: np.array([row[name] for row in rows])  # noqa: E731
    depth = column("tip_depth_m")
    figure = _figure(11.0)
    axes = _axes(figure, 4, sharex=True, height_ratios=[1.9, 0.8, 1.1, 1.1])
    axes[0].plot(depth, column("pile_alone_s"), color=_MUTED, linewidth=1.5, dashes=(6, 3), label="pile alone")
    axes[0].plot(depth, column("jackup_alone_s"), color=_MUTED, linewidth=1.5, dashes=(1.5, 1.5),
                 label="jack-up alone")
    for i, label in enumerate(("coupled, slowest", "coupled, second", "coupled, third")):
        axes[0].plot(depth, column(f"mode_{i + 1}_s"), color=_SERIES[i], linewidth=2, label=label)
    axes[0].set_ylabel("Natural period (s)")
    axes[0].set_ylim(0, None)
    _title(axes[0], "Natural periods")
    _legend(axes[0], loc="upper left", ncols=2)
    axes[1].plot(depth, column("coupling"), color=_SERIES[0], linewidth=2)
    axes[1].set_ylabel("Coupling (-)")
    axes[1].set_ylim(0, 1)
    _title(axes[1], "Coupling of the two slowest modes (1 = both move the hull equally)")
    for axis, name, title in ((axes[2], "gripper", "Gripper force, significant amplitude"),
                              (axes[3], "base_shear", "Base shear of all legs, significant amplitude")):
        for i, (sea, label) in enumerate(zip(output["seas"], _sea_labels(output["seas"]))):
            axis.plot(depth, column(f"{name}_sig_{label}_MN"), color=_SERIES[i % len(_SERIES)], linewidth=2,
                      label=f"{i + 1}. Hs {sea['hs_m']:g} m, Tp {sea['tp_s']:g} s")
        axis.set_ylabel("Force (MN)")
        axis.set_ylim(0, None)
        _title(axis, title)
    _legend(axes[2], loc="upper left")
    for i, axis in enumerate(axes):
        _seabed(axis, water, label=i == 0)
    axes[-1].set_xlabel("Pile tip depth below still water (m)")
    axes[-1].set_xlim(depth[0], depth[-1])
    figure.savefig(path)


def plot_raos(output: dict[str, Any], path: Path) -> None:
    """Force per metre of wave amplitude against wave period for up to three tip depths."""
    figure = _figure(6.6)
    axes = _axes(figure, 2, sharex=True)
    for axis, name, title in ((axes[0], "gripper_MN_m", "Gripper force per metre of wave amplitude"),
                              (axes[1], "base_shear_MN_m", "Base shear of all legs per metre of wave amplitude")):
        for i, rao in enumerate(output["raos"][:3]):
            buried = rao["penetration_m"]
            label = f"tip {rao['tip_depth_m']:g} m deep" + (f", {buried:g} m in soil" if buried else "")
            axis.plot(2.0 * np.pi / rao["omega_rad_s"], rao[name], color=_SERIES[i], linewidth=2, label=label)
        axis.set_ylabel("MN/m")
        axis.set_ylim(0, None)
        _title(axis, title)
    _legend(axes[0], loc="upper right")
    axes[-1].set_xlabel("Wave period (s)")
    axes[-1].set_xlim(3, 20)
    figure.savefig(path)


def plot_lowering(output: dict[str, Any], path: Path) -> None:
    """Coupled periods and gripper force through the lowering."""
    data, run = output["lowering"], output["lowering"]["run"]
    minutes = run.time_s / 60.0
    peak, band = data["sea_state"]["tp_s"], data["resonance_band"]
    figure = _figure(7.4)
    axes = _axes(figure, 3, sharex=True, height_ratios=[0.8, 1.3, 1.3])
    axes[0].plot(minutes, run.tip_depth_m, color=_SERIES[0], linewidth=2)
    axes[0].axhline(output["system"].site.water_depth_m, color=_MUTED, linewidth=1.2, dashes=(5, 3))
    axes[0].annotate("seabed", (0.01, output["system"].site.water_depth_m), xycoords=("axes fraction", "data"),
                     xytext=(0, -10), textcoords="offset points", fontsize=8.5, color=_MUTED)
    axes[0].invert_yaxis()
    axes[0].set_ylabel("Tip depth (m)")
    _title(axes[0], "Lowering")
    axes[1].axhspan(peak * (1 - band), peak * (1 + band), color=_GRID,
                    label=f"within {band:.0%} of Tp {peak:g} s")
    for i, label in enumerate(("slowest", "second", "third")):
        axes[1].plot(minutes, run.coupled_periods_s[:, i], color=_SERIES[i], linewidth=2, label=label)
    axes[1].set_ylabel("Coupled period (s)")
    axes[1].set_ylim(0, None)
    _title(axes[1], "Coupled natural periods")
    _legend(axes[1], loc="upper right")
    axes[2].plot(minutes, run.gripper_force_N[:, 0] / 1e6, color=_SERIES[0], linewidth=0.6, label=f"seed {data['seeds'][0]}")
    axes[2].plot(minutes, data["gripper_std_N"] / 1e6, color=_SERIES[1], linewidth=2,
                 label=f"standard deviation, 1 min window, {len(data['seeds'])} seed(s)")
    axes[2].set_ylabel("Force (MN)")
    _title(axes[2], "Gripper force")
    _legend(axes[2], loc="upper right")
    axes[-1].set_xlabel("Time (min)")
    axes[-1].set_xlim(0, minutes[-1])
    figure.savefig(path)


def write_outputs(output: dict[str, Any], directory: Path) -> dict[str, Any]:
    """Write every table and figure, and return the summary."""
    directory.mkdir(parents=True, exist_ok=True)
    _write_csv(directory / "sweep.csv", output["rows"])
    _write_csv(directory / "checks.csv", output["checks"])
    _write_csv(directory / "rao.csv", [
        {"tip_depth_m": rao["tip_depth_m"], "wave_period_s": float(2.0 * np.pi / rao["omega_rad_s"][i]),
         "gripper_MN_m": float(rao["gripper_MN_m"][i]), "base_shear_MN_m": float(rao["base_shear_MN_m"][i])}
        for rao in output["raos"] for i in range(len(rao["omega_rad_s"]))])
    if "sensitivity" in output:
        _write_csv(directory / "sensitivity.csv", output["sensitivity"])
    plot_sweep(output, directory / "sweep.png")
    plot_raos(output, directory / "rao.png")
    if "lowering" in output:
        plot_lowering(output, directory / "lowering.png")
    summary = summarise(output)
    (directory / "summary.json").write_text(json.dumps(summary, indent=2, allow_nan=False) + "\n", encoding="utf-8")
    return summary


def main(argv: list[str] | None = None) -> int:
    import yaml

    parser = argparse.ArgumentParser(description="Coupled periods of a hanging monopile and a jack-up.")
    parser.add_argument("input", type=Path)
    parser.add_argument("--output", type=Path, help="result directory (default: results beside the input)")
    args = parser.parse_args(argv)
    config = yaml.safe_load(args.input.read_text(encoding="utf-8"))["hanging_monopile"]
    directory = args.output or args.input.parent / "results"
    summary = write_outputs(calculate(config), directory)
    peak = summary["strongest_coupling"]
    print(f"Jack-up alone {summary['jackup_alone_s']:.2f} s. Pile alone {summary['pile_alone_s']['first']:.2f} s at the "
          f"first position, {summary['pile_alone_s']['at_seabed']:.2f} s at the seabed, "
          f"{summary['pile_alone_s']['last']:.2f} s at full depth.")
    print(f"Strongest coupling {peak['coupling']:.2f} at tip depth {peak['tip_depth_m']:g} m. "
          f"Checks {'passed' if summary['checks_passed'] else 'FAILED'}. Results in {directory}")
    return 0 if summary["checks_passed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
