"""Exercise the checkout's run-output rules in a disposable Git repository."""

import os
import subprocess
from pathlib import Path


def test_git_lists_inputs_and_baselines_but_skips_run_outputs(tmp_path):
    root = Path(__file__).resolve().parents[2]
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    env.update(GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1")
    subprocess.run(["git", "init", "-q"], cwd=tmp_path, env=env, check=True)
    policies = {".gitignore", "examples/demos/gtm/.gitignore"}
    for name in policies:
        target = tmp_path / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.write_bytes((root / name).read_bytes())

    generated = {
        "examples/results/summary.csv",
        "examples/complete_workflow/data/results/run/summary.csv",
        "examples/workflows/demo/results/summary.json",
        "examples/demos/gtm/results/parametric/demo_01/trial/cases.csv",
        "examples/analysis/case_T.csv",
        "tests/results/run.yml",
        "tests/analysis/case/results/plots/chart.png",
        "tests/case_T.csv",
        "src/digitalmodel/analysis/tests/test_data/case/results/output.csv",
        "src/digitalmodel/analysis/tests/case_T.csv",
    }
    retained = {
        "examples/cad/bracket_sweep/results/results.csv",
        "examples/demos/gtm/results/parametric/demo_01/baseline/cases.csv",
        "examples/analysis/case.csv",
        "tests/analysis/case/results.json",
        "tests/analysis/case/inputs/data.csv",
        "src/digitalmodel/analysis/results/__init__.py",
        "data/case_T.csv",
    }
    for name in generated | retained:
        target = tmp_path / name
        target.parent.mkdir(parents=True, exist_ok=True)
        target.touch()

    files = subprocess.check_output(
        ["git", "ls-files", "--others", "--exclude-standard"],
        cwd=tmp_path, env=env, text=True,
    )
    assert set(files.splitlines()) == retained | policies
