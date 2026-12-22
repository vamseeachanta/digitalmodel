"""Draw the synthetic lift and optionally replay it with local FFmpeg.

Run with Python 3.12 and the repository's existing dependencies. The four
stages follow the engineering scene template (Git blob 76645a1e08f1222abb3b8b43589e06d56ec5d488).
"""

import argparse
import subprocess
from pathlib import Path

import numpy as np
from matplotlib.animation import FFMpegWriter
from matplotlib.backends.backend_agg import FigureCanvasAgg
from matplotlib.figure import Figure
from matplotlib.patches import Polygon, Rectangle

from digitalmodel.common.limits import within_limit, within_limit_each
from digitalmodel.marine_ops.installation.models import CraneCurve, OperabilityResult
from digitalmodel.marine_ops.installation.operability import weather_window_operability
from digitalmodel.marine_ops.installation.sequence import (
    SequenceEstimate,
    estimate_sequence,
)

# Synthetic inputs from the wave_limit_case and crane veto tests in #5541.
TP_S = np.array([6.0, 8.0])
HS_M = np.array([1.0, 1.5, 2.0])
COUNTS = np.array([[2, 0], [1, 0], [0, 1]])  # rows Hs, columns Tp
ENVELOPE = OperabilityResult(
    hs_limit_m=1.0,
    tp_limits_s=np.array([1.0, 2.0]),  # Hs limits in metres at each Tp
    governing_criterion="crane_tip_heave",
    operability_pct=0.0,
    details={"tp_range_s": TP_S},
)
CRANE = CraneCurve(
    np.array([10.0, 20.0]), np.array([100.0, 60.0]), max_hook_load_te=100.0
)
LOAD_TE = 40.0 * 1.6
# Illustrative work hours. Actual phase durations are not established.
WORK_H = {"Approach": 1.5, "Crane deployment": 0.75, "Lowering": 3.0, "Touchdown": 0.75}

INK, BLUE, GREY = "#102941", "#196491", "#526679"
GREEN, RED = "#06684e", "#ac3040"
FAIR, POOR = "#d9f1e6", "#fce1de"


def plan_at(radius_m: float) -> SequenceEstimate:
    """Use the documented curve only between its two endpoints."""
    if not CRANE.radii_m[0] <= radius_m <= CRANE.radii_m[-1]:
        raise ValueError("crane rating outside the curve is not established")
    return estimate_sequence(
        WORK_H,
        weather_pct=weather_window_operability(ENVELOPE, HS_M, TP_S, COUNTS),
        dynamic_load_te=LOAD_TE,
        capacity_te=min(CRANE.max_hook_load_te, CRANE.capacity_at_radius(radius_m)),
    )


def _durations(ax, plan):
    y = np.arange(len(plan.phases))
    work = [p.work_h for p in plan.phases]
    ax.barh(y, work, color=BLUE, height=0.58, label="Work")
    ax.barh(
        y,
        [p.standby_h for p in plan.phases],
        left=work,
        color="#cedee9",
        edgecolor=GREY,
        linewidth=0,
        hatch="///",
        height=0.58,
        label="Standby",
    )
    for i, phase in enumerate(plan.phases):
        ax.text(
            phase.work_h / 2,
            i,
            f"{phase.work_h:g}",
            va="center",
            ha="center",
            color="white",
            weight="bold",
        )
        ax.text(
            phase.elapsed_h + 0.08, i, f"{phase.elapsed_h:g} h", va="center", color=INK
        )
    ax.set_yticks(y, [p.name for p in plan.phases])
    ax.set_xlim(0, max(p.elapsed_h for p in plan.phases) * 1.15)
    ax.set_xticks([])
    ax.invert_yaxis()
    ax.legend(loc="lower right", bbox_to_anchor=(1, 1), ncol=2, frameon=False)
    ax.set_frame_on(False)


def _waves(ax):
    limits = ENVELOPE.tp_limits_s
    ax.fill_between(TP_S, 0, limits, color=FAIR)
    ax.fill_between(TP_S, limits, 2.35, color=POOR)
    ax.plot(TP_S, limits, color=INK, lw=2)
    passes = within_limit_each(HS_M[:, None], limits)
    for i, j in zip(*np.nonzero(COUNTS)):
        x, y = TP_S[j], HS_M[i]
        ax.scatter(x, y, s=310, c=GREEN if passes[i, j] else RED, zorder=3)
        ax.text(
            x,
            y,
            str(COUNTS[i, j]),
            color="white",
            weight="bold",
            ha="center",
            va="center",
            zorder=4,
        )
    ax.text(6.2, 1.97, "NO-GO", color=RED, weight="bold")
    ax.text(7.55, 1.02, "GO", color=GREEN, weight="bold")
    ax.set(
        xlim=(5.86, 8.14),
        ylim=(0.7, 2.3),
        xticks=TP_S,
        yticks=HS_M,
        xlabel="Peak period, Tp (s)",
        ylabel="Significant wave height, Hs (m)",
    )
    return COUNTS[passes].sum()


def _crane(ax, plan):
    radius, rating = CRANE.radii_m, CRANE.capacities_te
    ax.fill_between(radius, 50, rating, color=FAIR)
    ax.fill_between(radius, rating, 110, color=POOR)
    ax.plot(radius, rating, color=INK, lw=2)
    ax.axhline(plan.dynamic_load_te, color=BLUE, ls="--", lw=2)
    ax.text(
        11,
        plan.dynamic_load_te + 3,
        f"Dynamic load {plan.dynamic_load_te:g} t",
        color=BLUE,
        weight="bold",
    )
    for r, c in zip(radius, rating, strict=True):
        color = GREEN if within_limit(plan.dynamic_load_te, c) else RED
        ax.scatter(r, c, s=75, color=color, zorder=3)
    ax.set(
        xlim=(9.4, 20.6),
        ylim=(50, 110),
        xticks=radius,
        yticks=[60, 80, 100],
        xlabel="Lift radius (m)",
        ylabel="Hook load (t)",
    )


def _scene(ax, plan, hour):
    """Schematic only. Progress follows the phase allowances in hours."""
    durations = np.array([p.elapsed_h for p in plan.phases])
    ends = np.cumsum(durations)
    approach, deploy, lower, land = np.clip(
        (hour - (ends - durations)) / durations, 0, 1
    )
    phase = min(ends.searchsorted(hour, side="left"), len(ends) - 1)
    ax.clear()
    ax.set(xlim=(0, 12), ylim=(0, 6))
    ax.set_axis_off()
    ax.axhspan(0.4, 3.6, color="#deeff7")
    ax.axhspan(0, 0.4, color="#d9d0bf")
    ax.axhline(3.6, color=BLUE, zorder=0.9)
    x = 2 + 3 * approach
    ax.add_patch(
        Polygon(
            [(x - 1.8, 3.9), (x + 1.9, 3.9), (x + 1.4, 3.35), (x - 1.6, 3.35)],
            color=INK,
        )
    )
    ax.add_patch(Rectangle((x - 1.4, 3.9), 0.9, 0.6, color=BLUE))
    ax.add_patch(Rectangle((x - 1.52, 4.5), 1.1, 0.33, color=INK))
    ax.plot([x - 1.4, x - 0.56], [4.67, 4.67], color="white", lw=2)
    ax.plot([x - 1, x - 1], [4.83, 5.15], color=INK)
    ax.plot([x - 0.3, x - 0.3], [3.9, 5.1], color=INK, lw=3)
    # Slewing projects an increasing horizontal reach in this side view.
    tip = x + 0.9 + 2.1 * max(0, 2 * deploy - 1)
    ax.plot([x - 0.3, tip], [5.1, 5.6], color=INK, lw=1)
    ax.plot([x, tip], [3.9, 5.6], lw=4, color="#c57916")
    bottom = 3.9 + 0.6 * min(1, 2 * deploy) - 3.7 * lower - 0.4 * land
    ax.plot([tip, tip], [5.6, bottom + 0.45], color=INK, lw=1.5)
    ax.add_patch(Rectangle((tip - 0.43, bottom), 0.86, 0.45, color="#c57916"))
    ax.plot([tip - 0.47, tip + 0.47], [bottom, bottom], color=INK, lw=2)
    ax.text(0.28, 0.72, plan.phases[phase].name, color=INK, weight="bold", fontsize=12)
    ax.text(11.7, 0.72, f"{hour:.1f} h", color=GREY, ha="right")


def chart() -> Figure:
    near, far = CRANE.radii_m
    plan, veto = plan_at(near), plan_at(far)
    fig = Figure(figsize=(12.8, 8), dpi=100, facecolor="white")
    FigureCanvasAgg(fig)
    fig.text(
        0.055,
        0.946,
        "SUBSEA INSTALLATION    /    SYNTHETIC LIFT",
        color=BLUE,
        weight="bold",
    )
    fig.text(
        0.055,
        0.883,
        f"{plan.work_h:g} h of work in {plan.elapsed_h:g} h at "
        f"{plan.available_pct:g}% availability",
        size=24,
        weight="bold",
        color=INK,
    )
    fig.text(
        0.055,
        0.84,
        f"At {near:g} m radius, the crane has "
        f"{plan.capacity_te - plan.dynamic_load_te:g} t to spare. "
        f"Weather adds an estimated {plan.standby_h:g} h of standby.",
        color=GREY,
        size=12,
    )
    _durations(fig.add_axes([0.166, 0.555, 0.35, 0.22]), plan)
    scene = fig.add_axes([0.575, 0.55, 0.37, 0.265])
    _scene(scene, plan, plan.elapsed_h)
    passed = _waves(fig.add_axes([0.088, 0.17, 0.38, 0.237]))
    _crane(fig.add_axes([0.565, 0.17, 0.38, 0.237]), plan)
    fig.text(0.055, 0.475, "Wave limit", color=INK, weight="bold", size=15)
    fig.text(
        0.055,
        0.438,
        f"{passed} of {COUNTS.sum()} observations at or below the limit. "
        "Dots show counts.",
        color=GREY,
        size=11,
    )
    fig.text(0.535, 0.475, "Crane capacity", color=INK, weight="bold", size=15)
    fig.text(
        0.535,
        0.438,
        f"NO-GO at {far:g} m. Load exceeds {veto.capacity_te:g} t by "
        f"{veto.dynamic_load_te - veto.capacity_te:g} t. Availability {veto.available_pct:g}%.",
        color=RED,
        size=11,
    )
    for ax in fig.axes:
        ax.tick_params(length=0, colors=INK, pad=6)
        ax.spines[["top", "right"]].set_visible(False)
    fig.text(
        0.055,
        0.036,
        "Proportional estimate only. An uninterrupted weather window is "
        "not established because the observations have no time order.",
        color=GREY,
        size=11,
    )
    return fig


def previews(fig: Figure, directory: Path) -> None:
    """Render both formats from the same frames. One second represents one hour."""
    directory.mkdir(parents=True, exist_ok=True)
    movie = directory / "installation_sequence.mp4"
    plan = plan_at(CRANE.radii_m[0])
    writer = FFMpegWriter(
        fps=10, codec="libx264", extra_args=["-threads", "2", "-pix_fmt", "yuv420p"]
    )
    with writer.saving(fig, str(movie), dpi=100):
        for frame in range(round(plan.elapsed_h * writer.fps)):
            _scene(fig.axes[1], plan, (frame + 1) / writer.fps)
            writer.grab_frame()
    subprocess.run(
        [
            "ffmpeg",
            "-loglevel",
            "error",
            "-y",
            "-i",
            str(movie),
            "-filter_complex",
            "split[a][b];[a]palettegen[p];[b][p]paletteuse",
            str(movie.with_suffix(".gif")),
        ],
        check=True,
    )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--chart", type=Path, default=Path(__file__).with_suffix(".png")
    )
    parser.add_argument("--previews", type=Path, help="Local directory for GIF and MP4")
    args = parser.parse_args()
    figure = chart()
    figure.savefig(args.chart)
    if args.previews:
        previews(figure, args.previews)
