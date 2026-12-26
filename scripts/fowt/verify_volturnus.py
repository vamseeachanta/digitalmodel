"""Replay both panel runs, print signed differences and write the verification plots."""

import argparse
from pathlib import Path
from time import perf_counter

import matplotlib
import numpy as np

matplotlib.use("Agg")
import matplotlib.pyplot as plt

from volturnus_bem import read_panels
from digitalmodel.floating_wind.iea15_orcaflex_spec import (
    load_sources,
    radiation_entries,
)
from digitalmodel.floating_wind.volturnus_dynamics import (
    decay,
    interpolate,
    linearize,
    operators,
    sea,
    tower_frequency,
)
from digitalmodel.floating_wind.volturnus_structure import assemble, _numeric

HERE = Path(__file__).resolve().parents[2] / "docs/domains/floating_wind/volturnus"
NAMES = ["Surge", "Heave", "Pitch"]
AXES = [0, 2, 4]
BLUE, RED, DARK = "#006E78", "#C05024", "#20384F"


def reference(basis, data, frequencies):
    """Linearly interpolate dimensional WAMIT values in frequency, including DC."""
    frequencies = _numeric("frequencies", frequencies)
    if frequencies.shape != (3,) or np.any(frequencies <= 0):
        raise ValueError("Expected positive surge, heave and pitch frequencies")
    env = basis["environment"]
    rho = env["water_density"]["value"]
    gravity = env["gravity"]["value"]
    radiation = radiation_entries(data, rho)[1:][::-1]
    frequency = [0.0] + [1 / r["period"] for r in radiation]
    dc = data["hydrodynamics"]["added_mass_zero_frequency_nondimensional"]["value"]
    forces = np.loadtxt(HERE / "wamit3.csv", delimiter=",", skiprows=1)
    result = []
    for i, hz in zip(AXES, frequencies):
        a = np.interp(
            hz, frequency, [rho * dc[i][i]] + [r["added_mass"][i][i] for r in radiation]
        )
        b = np.interp(hz, frequency, [0.0] + [r["damping"][i][i] for r in radiation])
        period, _, real, imag = forces[forces[:, 1] == i + 1].T
        if hz > min(frequency[-1], 1 / period[-1]):
            raise ValueError("Requested frequency exceeds WAMIT coverage")
        f = np.interp(hz, np.r_[0.0, 1 / period], np.r_[0.0j, real + 1j * imag])
        result.append([a, b, abs(f) * rho * gravity])
    return np.array(result)


def coefficients(p, hz):
    return np.array(
        [
            [
                interpolate(p, "added", h)[i, i],
                interpolate(p, "damping", h)[i, i],
                abs(interpolate(p, "force", h)[i]),
            ]
            for i, h in zip(AXES, hz, strict=True)
        ]
    )


def chart(title, xlabel, ylabel):
    fig, ax = plt.subplots(figsize=(6.4, 2.9), layout="constrained")
    ax.set_title(title, loc="left", color=DARK, weight="bold", pad=42)
    ax.set(xlabel=xlabel, ylabel=ylabel)
    ax.spines[["top", "right"]].set_visible(False)
    ax.grid(axis="y", alpha=0.2)
    return fig, ax


def save(fig, path):
    fig.savefig(path, metadata={"Date": None})
    plt.close(fig)
    # Matplotlib leaves a trailing space after each SVG path coordinate.
    svg = path.read_text(encoding="utf-8")
    path.write_text(svg.replace(" \n", "\n"), encoding="utf-8")


def panel_checks(basis, data, coarse, fine, out):
    frequencies = np.array(basis["published"]["natural_frequencies"]["value"])[AXES]
    ref = reference(basis, data, frequencies)
    a, b = [coefficients(p, frequencies) for p in (coarse, fine)]
    print("WAMIT, coarse, fine, fine vs WAMIT %, fine vs coarse %")
    print(
        np.c_[
            ref.ravel(),
            a.ravel(),
            b.ravel(),
            (100 * (b / ref - 1)).ravel(),
            (100 * (b / a - 1)).ravel(),
        ]
    )
    nearest = np.array([0.05, 0.30, 0.25]) / (2 * np.pi)
    direct = reference(basis, data, nearest)
    print("Nearest WAMIT rows, fine, signed difference %")
    compared = coefficients(fine, nearest)
    print(np.c_[direct, compared, 100 * (compared / direct - 1)])
    for j, title in enumerate(
        ["Added mass", "Radiation damping", "Excitation magnitude"]
    ):
        fig, ax = chart(
            title + " at the published frequencies", "", "Difference from WAMIT (%)"
        )
        x = np.arange(3)
        for dx, vals, label, color in [(-0.15, a, "4 m", DARK), (0.15, b, "2 m", BLUE)]:
            ax.bar(
                x + dx,
                100 * (vals[:, j] / ref[:, j] - 1),
                width=0.29,
                color=color,
                label=label,
            )
        ax.set_xticks(x, [f"{name}  {hz:g} Hz" for name, hz in zip(NAMES, frequencies)])
        ax.axhline(0, color=DARK, lw=0.8)
        ax.legend(ncols=2, bbox_to_anchor=(1, 1.22), loc="upper right")
        save(fig, out / f"bem-{j}.svg")
    fig, ax = chart(
        "Mesh sensitivity of heave radiation damping", "Frequency (Hz)", "B33 (kN s/m)"
    )
    for panels, color in [(coarse, DARK), (fine, BLUE)]:
        band_hz = (panels["hz"] >= 0.02) & (panels["hz"] <= 0.5)
        ax.plot(
            panels["hz"][band_hz],
            panels["damping"][band_hz, 2, 2] / 1000,
            color=color,
            label=f"{panels['panels']:,} panels",
        )
    ax.set_yscale("symlog", linthresh=10)
    ax.axhline(0, color=DARK, lw=0.6)
    ax.axvspan(0.30, 0.50, color=RED, alpha=0.08)
    ax.legend(ncols=2, bbox_to_anchor=(1, 1.22), loc="upper right")
    save(fig, out / "mesh.svg")
    for lo, hi in [(0.02, 0.30), (0.30, 0.50)]:
        mask = (fine["hz"] >= lo if lo == 0.02 else fine["hz"] > lo) & (
            fine["hz"] <= hi
        )
        for key in ["added", "damping", "force"]:

            def band(p):
                v = p[key][mask]
                return v[:, AXES] if key == "force" else v[:, AXES, AXES]

            print(
                lo,
                hi,
                key,
                "mesh L2 %",
                100
                * np.linalg.norm(band(fine) - band(coarse), axis=0)
                / np.linalg.norm(band(fine), axis=0),
            )


def magnitudes(model, p, hz):
    return abs(operators(model, p, hz)[:, AXES]) * [1.0, 1.0, 180 / np.pi]


def motions(rigid, flex, p, out):
    ref = np.loadtxt(HERE / "openfast.csv", delimiter=",", skiprows=1)
    period, published = ref[:, 0], ref[:, 1:]
    computed = magnitudes(rigid, p, 1 / period)
    print(
        "10 s rigid, OpenFAST, difference %",
        computed[period == 10],
        published[period == 10],
        100 * (computed[period == 10] / published[period == 10] - 1),
    )
    print(
        "RAO relative L2 %",
        100
        * np.linalg.norm(computed - published, axis=0)
        / np.linalg.norm(published, axis=0),
    )
    np.savetxt(
        out / "rao.csv",
        np.c_[period, computed, magnitudes(flex, p, 1 / period)],
        fmt="%.6g",
        delimiter=",",
        comments="",
        header="period_s,rigid_surge_m_m,rigid_heave_m_m,rigid_pitch_deg_m,flex_surge_m_m,flex_heave_m_m,flex_pitch_deg_m",
    )
    t = np.linspace(4.0, 30.0, 1001)
    locked, elastic = [magnitudes(m, p, 1 / t) for m in (rigid, flex)]
    for i, name in enumerate(NAMES):
        fig, ax = chart(
            f"{name} response at still water level",
            "Wave period (s)",
            "deg/m" if i == 2 else "m/m",
        )
        ax.plot(t, locked[:, i], color=BLUE, label="Rigid")
        ax.plot(t, elastic[:, i], "--", color=RED, label="Flexible")
        ax.scatter(period, published[:, i], s=15, color=DARK, label="OpenFAST")
        ax.legend(ncols=3, loc="upper right", bbox_to_anchor=(1, 1.22))
        save(fig, out / f"rao-{i}.svg")


def releases(flex, p, basis, out):
    for i, (axis, duration) in enumerate(zip(AXES, [900, 160, 200])):
        time, signal, period = decay(flex, p, axis, duration)
        target = basis["published"]["natural_periods"]["value"][axis]
        print(NAMES[i], period, target, 100 * (period / target - 1))
        fig, ax = chart(f"{NAMES[i]} free decay", "Time (s)", "Fraction of release")
        for t in np.arange(target, duration, target):
            ax.axvline(t, color=RED, lw=1, ls="--")
        ax.plot(time, signal, color=BLUE, label=f"Coupled  {period:.2f} s")
        ax.plot([], [], "--", color=RED, label=f"Table 11  {target:.2f} s")
        ax.legend(ncols=2, bbox_to_anchor=(1, 1.22), loc="upper right")
        save(fig, out / f"decay-{i}.svg")


def sensitivity(basis, data, coarse, fine, flex):
    """Repeat the releases with refinement in space and time."""
    low = linearize(basis, assemble(basis, data, coarse["stiffness"]), coarse)
    print("Coarse coupled FA1", tower_frequency(low, coarse))
    for axis, duration in zip(AXES, [900, 160, 200]):
        print(
            "Coarse and refined time/memory periods (s)",
            decay(low, coarse, axis, duration)[2],
            decay(flex, fine, axis, duration, dt=0.05, memory=180.0)[2],
        )


def run(folder, out):
    plt.rcParams.update(
        {
            "svg.hashsalt": "volturnus",
            "svg.fonttype": "none",
            "font.size": 10,
            "legend.frameon": False,
        }
    )
    out.mkdir(parents=True, exist_ok=True)
    basis, data = load_sources()
    coarse, p = [read_panels(folder, step) for step in (4, 2)]
    for panels in (coarse, p):
        print(panels["panels"], "panels", panels["seconds"], "s")
    panel_checks(basis, data, coarse, p, out)
    start = perf_counter()
    frame = assemble(basis, data, p["stiffness"])
    rigid, flex = [linearize(basis, frame, p, flexible=f) for f in (False, True)]
    tower = tower_frequency(flex, p)
    print("Fixed-interface Hz", frame.fixed_omega / (2 * np.pi))
    print("Coupled FA1", tower, 0.496, 100 * (tower / 0.496 - 1))
    print("Assembly, two equilibria and tower root (s)", perf_counter() - start)
    fig, ax = chart("First fore-aft bending mode", "Frequency (Hz)", "")
    for i, (label, hz, color) in enumerate(
        zip(
            ["Fixed base", "Coupled", "Table 8"],
            [frame.fixed_omega[0] / (2 * np.pi), tower, 0.496],
            [DARK, BLUE, RED],
        )
    ):
        ax.barh(label, hz, color=color, height=0.5)
        ax.text(hz + 0.005, i, f"{hz:.4f}", va="center")
    ax.set_xlim(0, 0.60)
    save(fig, out / "tower.svg")
    start = perf_counter()
    releases(flex, p, basis, out)
    print("Releases with plots (s)", perf_counter() - start)
    start = perf_counter()
    motions(rigid, flex, p, out)
    print("RAOs with plots (s)", perf_counter() - start)
    thrust = basis["turbine"]["rated_rotor_thrust"]["value"]
    fig, ax = chart("Tower-base fore-aft moment at rated thrust", "Time (s)", "MN m")
    start = perf_counter()
    for flexible, label, color in [(False, "Rigid", DARK), (True, "Flexible", RED)]:
        model = linearize(basis, frame, p, thrust, flexible)
        x = sea(model, frame, p, thrust)
        print(label, "mean pose", model.mean[:6])
        print("mean, std, min, max (MN m)", x.mean(), x.std(), x.min(), x.max())
        ax.plot(np.arange(480) / 4, x[:480], color=color, label=label)
        power = abs(np.fft.rfft(x - x.mean())) ** 2
        hz = np.fft.rfftfreq(len(x), 0.25)
        print("Variance above 0.30 Hz (%)", 100 * power[hz > 0.30].sum() / power.sum())
    print("Sea with two equilibria (s)", perf_counter() - start)
    ax.legend(ncols=2, bbox_to_anchor=(1, 1.22), loc="upper right")
    save(fig, out / "moment.svg")
    start = perf_counter()
    sensitivity(basis, data, coarse, p, flex)
    print("Sensitivity (s)", perf_counter() - start)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("folder", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    run(args.folder, args.output)
