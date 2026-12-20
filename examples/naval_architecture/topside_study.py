"""Run the topside angle study from its YAML and write the figure and tables.

Usage: python examples/naval_architecture/topside_study.py [study.yml] [out_dir]
"""

import sys
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
import yaml  # noqa: E402

from digitalmodel.naval_architecture.topside_gz import topside_study  # noqa: E402

HERE = Path(__file__).resolve().parent
SETS = (("equal_kg", "Equal KG"), ("adjusted_kg", "KG adjusted for topside steel"))


def _area(value) -> str:
    return "n/a" if value is None else f"{value:.4f}"


def _angle(value) -> str:
    return "none" if value is None else f"{value:.1f}"


def table(cases) -> str:
    head = (
        "| Topside (deg) | KG (m) | GM (m) | Max GZ (m) | at (deg) | Deck edge "
        "immersion (deg) | Deck breadth (m) | Area 0-30 (m·rad) | Area 0-40 (m·rad) "
        "| Area 30-40 (m·rad) | GZ at 30 (m) |"
    )
    lines = [head, "|" + "---|" * 11]
    for c in cases:
        # Criteria rows are in a fixed order (areas to 30 deg, to 40 deg or
        # downflooding, between); their names change with the curve, so they
        # are read by position. GZ at 30 deg comes from the curve itself.
        areas = [row["value"] for row in c["imo_part_a_2_2"]["criteria"][:3]]
        gz_30 = float(np.interp(30.0, c["angles_deg"], c["gz_m"]))
        lines.append(
            f"| {c['topside_deg']:+.0f} | {c['kg_m']:.3f} | {c['gm_m']:.3f} | "
            f"{c['max_gz_m']:.3f} | {c['angle_of_max_gz_deg']:.0f} | "
            f"{_angle(c['deck_edge_immersion_deg'])} | {c['deck_breadth_m']:.3f} | "
            f"{_area(areas[0])} | {_area(areas[1])} | {_area(areas[2])} | {gz_30:.3f} |"
        )
    return "\n".join(lines)


def main(study=HERE / "topside_study.yml", out=HERE):
    config = yaml.safe_load(Path(study).read_text(encoding="utf-8"))
    result = topside_study(config)
    out = Path(out)
    out.mkdir(parents=True, exist_ok=True)
    present = [(key, title) for key, title in SETS if key in result]
    fig, axes = plt.subplots(
        1, len(present), figsize=(5.5 * len(present), 4.2), sharey=True, squeeze=False
    )
    for ax, (key, title) in zip(axes[0], present):
        for case in result[key]:
            ax.plot(
                case["angles_deg"], case["gz_m"], label=f"{case['topside_deg']:+.0f}°"
            )
        ax.axhline(0, color="0.6", lw=0.8)
        ax.set_title(title)
        ax.set_xlabel("Heel (deg)")
        ax.grid(alpha=0.3)
    axes[0][0].set_ylabel("GZ (m)")
    axes[0][-1].legend(title="Topside angle", fontsize=8)
    fig.tight_layout()
    fig.savefig(out / "topside-gz-family.png", dpi=110)
    text = "\n".join(f"### {title}\n\n{table(result[key])}\n" for key, title in present)
    (out / "topside-study-tables.md").write_text(text, encoding="utf-8")
    print(text)


if __name__ == "__main__":
    main(*sys.argv[1:3])
