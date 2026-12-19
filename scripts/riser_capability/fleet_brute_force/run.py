"""Run every riser tool on every case; identical inputs are evaluated once and joined back."""

import argparse
import hashlib
import json
import os
import platform
import subprocess
import time
from multiprocessing import Pool
from pathlib import Path

for _name in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS"):
    os.environ.setdefault(_name, "1")  # one thread per worker process

import pandas as pd  # noqa: E402

import digitalmodel  # noqa: E402

if __package__:
    from . import tools
    from .matrix import DATA, ROOT, build_cases, study
else:
    import tools
    from matrix import DATA, ROOT, build_cases, study

# Case fields that label a case but are not consumed by any tool.
LABELS = ("case_id", "host_id", "depth_basis")


def tool_inputs(case):
    """Merge the metocean class into a case and drop the labels."""
    inputs = {k: v for k, v in case.items() if k not in LABELS}
    sea = study()["metocean"].get(case.get("metocean"))
    if sea:
        values = {k: sea[k]["value"] for k in ("hs_m", "tp_s", "current_m_s", "wind_m_s")}
        values["offset_pct"] = sea["rig_offset_pct" if case["family"] == "drilling" else "host_offset_pct"]["value"]
        inputs.update(values)
        if case["family"] == "production":
            inputs["long_term"] = {k: sea["long_term"][k] for k in ("hs_m", "return_period_yr")}
    return inputs


def digest(inputs):
    return hashlib.sha256(json.dumps(inputs, sort_keys=True).encode()).hexdigest()[:16]


def evaluate(item):
    key, inputs = item
    started = time.perf_counter()
    outcome = tools.RUNNERS[inputs["family"]](inputs)
    return key, outcome, time.perf_counter() - started


def source_digest():
    """Hash of the tool sources, so a result names the code that made it."""
    digest_ = hashlib.sha256()
    folders = ("drilling_riser", "riser_configuration_screen", "subsea/catenary_riser", "viv_screening", "riser_fatigue",
               "riser_database", "marine_ops/marine_analysis/catenary", "orcaflex/viv_screening.py", "fatigue")
    for folder in folders:
        path = ROOT / "src/digitalmodel" / folder
        for file in sorted([path] if path.is_file() else path.rglob("*.py")):
            digest_.update(file.read_bytes())
    return digest_.hexdigest()[:16]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--workers", type=int, default=max(1, (os.cpu_count() or 2) - 4))
    parser.add_argument("--limit", type=int, help="evaluate every n-th unique input only")
    parser.add_argument("--output", type=str, default=str(ROOT / "results/riser-fleet"))
    args = parser.parse_args()
    started = time.perf_counter()
    cases = build_cases()
    keys, unique = [], {}
    for case in cases:
        inputs = tool_inputs(case)
        key = digest(inputs)
        keys.append(key)
        unique.setdefault(key, inputs)
    items = list(unique.items())[:: args.limit or 1]
    results, cpu = {}, 0.0
    with Pool(args.workers) as pool:
        for key, outcome, seconds in pool.imap_unordered(evaluate, items, chunksize=8):
            results[key] = outcome
            cpu += seconds
    version, sources = digitalmodel.__version__, source_digest()
    rows = []
    for case, key in zip(cases, keys):
        label = {k: v for k, v in case.items() if k != "particulars"}
        for tool, outcome in results.get(key, {}).items():
            rows.append({**label, "tool": tool, **outcome, "inputs_sha256": key})
    table = pd.DataFrame(rows)
    table["tool_version"], table["tool_sources_sha256"] = version, sources
    out = Path(args.output)
    out.mkdir(parents=True, exist_ok=True)
    table.to_parquet(out / "results.parquet", compression="zstd", index=False)
    commit = subprocess.run(["git", "rev-parse", "HEAD"], cwd=ROOT, capture_output=True, text=True, check=True).stdout.strip()
    manifest = {"cases": len(cases), "unique_inputs": len(unique), "evaluated_inputs": len(items), "tool_runs": len(table),
                "workers": args.workers, "wall_time_s": round(time.perf_counter() - started, 1), "cpu_time_s": round(cpu, 1),
                "tool_version": version, "tool_sources_sha256": sources, "base_commit": commit,
                "study_sha256": hashlib.sha256((DATA / "study.yml").read_bytes()).hexdigest(),
                "python": platform.python_version()}
    (out / "manifest.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    print(json.dumps(manifest, indent=2))


if __name__ == "__main__":
    main()
