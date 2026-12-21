"""Build the worked example of the code-sensitivity workflow: one table and one plot.

    python examples/workflows/code-sensitivity/build_example.py

Reads input.yml beside this file, runs code_sensitivity, rewrites the table in
README.md between its markers and writes code-sensitivity-pressure-containment.svg.
The same input gives the same table and the same SVG.
"""
from __future__ import annotations

import sys
from pathlib import Path

import yaml

from digitalmodel.code_sensitivity import code_sensitivity

HERE = Path(__file__).resolve().parent
README = HERE / "README.md"
FIGURE = HERE / "code-sensitivity-pressure-containment.svg"
START, END = "<!-- table:start -->", "<!-- table:end -->"


def run() -> dict:
    settings = yaml.safe_load((HERE / "input.yml").read_text(encoding="utf-8"))["code_sensitivity"]
    return code_sensitivity(settings["module"], settings["inputs"], settings["code"])


def table(result: dict) -> str:
    pressure = result["inputs"]["internal_pressure_mpa"]
    lines = ["| Code | Safety format | Utilisation | Pressure at utilisation 1 (MPa) | Ratio to chosen | Verdict | Main cause of the difference |",
             "|---|---|---:|---:|---:|---|---|"]
    for row in result["codes"]:
        verdict = {True: "passes", False: "fails", None: "-"}[row["verdict"]]
        if not row["comparable"]:
            ratio, cause = "not comparable", row["reason"]
        elif row["code"] == result["chosen_code"]:
            ratio, cause = "1.000 (chosen)", "-"
        else:
            ratio = f"{row['ratio_to_chosen']:.3f}"
            cause = row["main_cause"] or "not separable: the function reports the design value only"
        lines.append(f"| {row['code']} | {row['safety_format']} | {row['value']:.4f} | {pressure / row['value']:.2f} "
                     f"| {ratio} | {verdict} | {cause} |")
    return "\n".join(lines)


def figure(result: dict, path: Path) -> None:
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    plt.rcParams["svg.hashsalt"] = "code-sensitivity"
    rows = list(reversed(result["codes"]))
    fig, ax = plt.subplots(figsize=(7.0, 3.8))
    for i, row in enumerate(rows):
        chosen = row["code"] == result["chosen_code"]
        ax.barh(i, row["value"], color="#1f6f78" if chosen else ("#9aa5ab" if row["comparable"] else "white"),
                edgecolor="#333333", hatch=None if row["comparable"] else "///")
        label = "chosen" if chosen else (f"{row['ratio_to_chosen']:.3f} x chosen" if row["comparable"] else "not comparable")
        ax.text(row["value"] + 0.004, i, label, va="center", fontsize=8)
    ax.set_yticks(range(len(rows)), [r["code"] for r in rows], fontsize=8)
    ax.set_xlabel("Utilisation of the containment check at 10 MPa (-)")
    ax.set_xlim(0, max(r["value"] for r in rows) * 1.35)
    fig.tight_layout()
    fig.savefig(path, format="svg", metadata={"Date": None})
    plt.close(fig)


def main() -> int:
    result = run()
    text = README.read_text(encoding="utf-8")
    head, rest = text.split(START, 1)
    _, tail = rest.split(END, 1)
    README.write_text(f"{head}{START}\n{table(result)}\n{END}{tail}", encoding="utf-8")
    figure(result, FIGURE)
    return 0


if __name__ == "__main__":
    sys.exit(main())
