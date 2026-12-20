"""Run the topside angle study from its YAML and write the figure and tables.

Usage: python examples/naval_architecture/topside_study.py [study.yml] [out_dir]
"""

import sys
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
import yaml  # noqa: E402

from digitalmodel.naval_architecture.topside_gz import topside_study  # noqa: E402

HERE = Path(__file__).resolve().parent
ROWS = (
    "Area under GZ to 30°",
    "Area under GZ to 40°",
    "Area 30° to 40°",
    "GZ at 30°",
    "Angle of max GZ",
    "Initial GM",
)


def table(cases) -> str:
    head = (
        "| Topside (deg) | KG (m) | GM (m) | Max GZ (m) | at (deg) | Deck edge "
        "immersion (deg) | Deck breadth (m) | Area 0-30 (m·rad) | Area 0-40 (m·rad) "
        "| Area 30-40 (m·rad) | GZ at 30 (m) |"
    )
    lines = [head, "|" + "---|" * 11]
    for c in cases:
        v = {row["name"]: row["value"] for row in c["imo_part_a_2_2"]["criteria"]}
        lines.append(
            f"| {c['topside_deg']:+.0f} | {c['kg_m']:.3f} | {c['gm_m']:.3f} | "
            f"{c['max_gz_m']:.3f} | {c['angle_of_max_gz_deg']:.0f} | "
            f"{c['deck_edge_immersion_deg']:.1f} | {c['deck_breadth_m']:.3f} | "
            f"{v[ROWS[0]]:.4f} | {v[ROWS[1]]:.4f} | {v[ROWS[2]]:.4f} | {v[ROWS[3]]:.3f} |"
        )
    return "\n".join(lines)


def main(study=HERE / "topside_study.yml", out=HERE):
    config = yaml.safe_load(Path(study).read_text(encoding="utf-8"))
    result = topside_study(config)
    out = Path(out)
    out.mkdir(parents=True, exist_ok=True)
    fig, axes = plt.subplots(1, 2, figsize=(11, 4.2), sharey=True)
    for ax, key, title in (
        (axes[0], "equal_kg", "Equal KG"),
        (axes[1], "adjusted_kg", "KG adjusted for topside steel"),
    ):
        for case in result[key]:
            ax.plot(
                case["angles_deg"], case["gz_m"], label=f"{case['topside_deg']:+.0f}°"
            )
        ax.axhline(0, color="0.6", lw=0.8)
        ax.set_title(title)
        ax.set_xlabel("Heel (deg)")
        ax.grid(alpha=0.3)
    axes[0].set_ylabel("GZ (m)")
    axes[1].legend(title="Topside angle", fontsize=8)
    fig.tight_layout()
    fig.savefig(out / "topside-gz-family.png", dpi=110)
    text = (
        "### Equal KG\n\n" + table(result["equal_kg"]) + "\n\n"
        "### KG adjusted for topside steel\n\n" + table(result["adjusted_kg"]) + "\n"
    )
    (out / "topside-study-tables.md").write_text(text, encoding="utf-8")
    print(text)


if __name__ == "__main__":
    main(*sys.argv[1:3])
