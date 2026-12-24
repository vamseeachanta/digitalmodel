"""scripts/benchmarks/promote_gaps.py on a synthetic benchmark (no physics values).

The fixture benchmark's run_case passes a case when its ``got`` equals its
``expected``; the counts asserted below are the enumerated fixture cases.
"""
from __future__ import annotations

import importlib.util
import sys
from pathlib import Path

import yaml

_SCRIPT = Path(__file__).resolve().parents[2] / "scripts" / "benchmarks" / "promote_gaps.py"
_spec = importlib.util.spec_from_file_location("promote_gaps", _SCRIPT)
pg = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = pg
_spec.loader.exec_module(pg)

RUN_PY = '''
import yaml
def load_cases(path):
    return yaml.safe_load(path.read_text(encoding="utf-8"))["cases"]
def run_case(case):
    return {"id": case["id"], "passes": case["got"] == case["expected"]}
'''

CASES_YAML = """\
# Synthetic cases. known_gap marks a case expected to fail.
schema: 1
cases:

- id: plain-pass
  got: 1
  expected: 1

- id: gap-now-passes
  known_gap: "#11"   # issue holds the evidence
  got: 2
  expected: 2

- id: gap-block-now-passes
  known_gap:
    issue: 12
    note: fixed upstream
  got: 3
  expected: 3

- id: gap-still-fails
  known_gap: "#13"
  got: 4
  expected: 5
"""

README = """\
# Synthetic benchmark

**1 of 4 cases pass.** The failures have open issues:

| Case | Issue |
|---|---|
| `gap-now-passes` | #11 |
| `gap-block-now-passes` | #12 |
| `gap-still-fails` | #13 |
"""


def _bench(tmp_path: Path) -> Path:
    d = tmp_path / "benchmarks" / "synthetic"
    d.mkdir(parents=True)
    (d / "run.py").write_text(RUN_PY, encoding="utf-8")
    (d / "cases.yaml").write_text(CASES_YAML, encoding="utf-8")
    (d / "README.md").write_text(README, encoding="utf-8")
    return d


def test_promotes_passing_gaps_and_updates_score(tmp_path):
    d = _bench(tmp_path)
    assert pg.main(["synthetic", "--root", str(tmp_path)]) == 0

    text = (d / "cases.yaml").read_text(encoding="utf-8")
    cases = {c["id"]: c for c in yaml.safe_load(text)["cases"]}
    assert "known_gap" not in cases["gap-now-passes"]
    assert "known_gap" not in cases["gap-block-now-passes"]
    assert cases["gap-still-fails"]["known_gap"] == "#13"
    # Only the two known_gap entries (one line, one three-line block) are removed.
    removed = set(CASES_YAML.splitlines()) - set(text.splitlines())
    assert removed == {'  known_gap: "#11"   # issue holds the evidence', "  known_gap:",
                       "    issue: 12", "    note: fixed upstream"}
    assert len(CASES_YAML.splitlines()) - len(text.splitlines()) == 4
    assert text.startswith("# Synthetic cases.")

    readme = (d / "README.md").read_text(encoding="utf-8")
    assert "**3 of 4 cases pass.**" in readme
    assert "`gap-now-passes`" not in readme and "`gap-block-now-passes`" not in readme
    assert "`gap-still-fails`" in readme


def test_dry_run_and_no_gap_leave_files_unchanged(tmp_path, capsys):
    d = _bench(tmp_path)
    assert pg.main(["synthetic", "--root", str(tmp_path), "--dry-run"]) == 0
    assert "would promote 2: gap-now-passes, gap-block-now-passes" in capsys.readouterr().out
    assert (d / "cases.yaml").read_text(encoding="utf-8") == CASES_YAML
    assert (d / "README.md").read_text(encoding="utf-8") == README

    pg.main(["synthetic", "--root", str(tmp_path)])
    after = (d / "cases.yaml").read_text(encoding="utf-8")
    assert pg.main(["synthetic", "--root", str(tmp_path)]) == 0  # second run: nothing to do
    assert (d / "cases.yaml").read_text(encoding="utf-8") == after


def test_missing_benchmark_exits_2(tmp_path):
    assert pg.main(["absent", "--root", str(tmp_path)]) == 2


def test_unexpected_failure_blocks_promotion(tmp_path):
    d = _bench(tmp_path)
    broken = CASES_YAML.replace("  got: 1\n", "  got: 0\n")
    (d / "cases.yaml").write_text(broken, encoding="utf-8")
    assert pg.main(["synthetic", "--root", str(tmp_path)]) == 2
    assert (d / "cases.yaml").read_text(encoding="utf-8") == broken
    assert (d / "README.md").read_text(encoding="utf-8") == README
