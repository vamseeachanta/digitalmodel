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


# --- Follow-up to #6524 (after-merge read) -------------------------------

# The fatigue-cp README wording at the merge commit (score line and gap table).
FATIGUE_CP_README = """\
# Fatigue and corrosion protection benchmark (fatigue-cp)

**187 of 188 cases pass.** The 1 failure is a confirmed discrepancy with an open issue (label `benchmark-gap`):

| Case | Expected | Computed | Issue |
|---|---|---|---|
| `corr-norsok-m506-20c-1bar-ph4-6` | 4.79 mm/y (NORSOK M-506 K_t table) | 0.826 mm/y (unconservative) | [#5789](https://github.com/vamseeachanta/digitalmodel/issues/5789) |

```sh
python benchmarks/fatigue-cp/run.py            # every case, then the score
```
"""


def test_update_score_last_gap_drops_failure_clause_and_table():
    # 188 cases, 1 gap promoted: 187 + 1 = 188 pass, 188 - 188 = 0 failures left.
    out = pg.update_score(FATIGUE_CP_README, 188, 188, ["corr-norsok-m506-20c-1bar-ph4-6"])
    assert "**188 of 188 cases pass.**\n\n```sh" in out
    assert "failure" not in out
    assert "| Case |" not in out and "|---|" not in out
    assert out.startswith("# Fatigue and corrosion protection benchmark (fatigue-cp)\n\n")


def test_update_score_rewrites_failure_count():
    readme = ("**3 of 5 cases pass.** The 2 failures have open issues:\n\n"
              "| Case | Issue |\n|---|---|\n| `a` | #1 |\n| `b` | #2 |\n\nTail.\n")
    # 5 cases, 2 gaps, 1 promoted: 3 + 1 = 4 pass, 5 - 4 = 1 failure left.
    out = pg.update_score(readme, 4, 5, ["a"])
    assert out.startswith("**4 of 5 cases pass.** The 1 failure is a confirmed "
                          "discrepancy with an open issue (label `benchmark-gap`):\n")
    assert "2 failures" not in out
    assert "| `a` |" not in out and "| `b` | #2 |" in out
    assert out.endswith("| `b` | #2 |\n\nTail.\n")


def test_update_score_drops_rows_only_in_gap_table():
    readme = ("**1 of 3 cases pass.** The 2 failures have open issues:\n\n"
              "| Case | Issue |\n|---|---|\n| `a` | #1 |\n| `b` | #2 |\n\n"
              "## Coverage\n\n| Case | Topic |\n|---|---|\n| `a` | corrosion |\n")
    out = pg.update_score(readme, 2, 3, ["a"])
    assert "| `a` | corrosion |" in out
    assert "| `a` | #1 |" not in out


def test_update_score_without_score_line_changes_nothing():
    readme = "**1 of 2 cases pass** (no period)\n\n| Case |\n|---|\n| `a` |\n"
    assert pg.update_score(readme, 2, 2, ["a"]) == readme


def test_missing_score_line_warns_and_is_not_reported_updated(tmp_path, capsys):
    d = _bench(tmp_path)
    (d / "README.md").write_text(README.replace("cases pass.**", "cases pass**"),
                                 encoding="utf-8")
    assert pg.main(["synthetic", "--root", str(tmp_path)]) == 0
    captured = capsys.readouterr()
    assert "README score updated" not in captured.out
    assert "no '**P of T cases pass.**' line" in captured.err


SAME_INDENT_SEQ = """\
cases:
- id: a
  known_gap:
  - "#1"
  - "#2"
  got: 1
  expected: 1
- id: b
  got: 2
  expected: 2
"""


def test_remove_known_gap_same_indent_block_sequence():
    out = pg.remove_known_gap(SAME_INDENT_SEQ, "a")
    assert yaml.safe_load(out) == {"cases": [{"id": "a", "got": 1, "expected": 1},
                                             {"id": "b", "got": 2, "expected": 2}]}


def test_same_indent_block_sequence_promoted_end_to_end(tmp_path):
    d = _bench(tmp_path)
    (d / "cases.yaml").write_text(SAME_INDENT_SEQ, encoding="utf-8")
    assert pg.main(["synthetic", "--root", str(tmp_path)]) == 0
    assert yaml.safe_load((d / "cases.yaml").read_text(encoding="utf-8"))["cases"][0] == \
        {"id": "a", "got": 1, "expected": 1}


def test_unparseable_edit_restores_file_and_exits_2(tmp_path, monkeypatch):
    d = _bench(tmp_path)
    monkeypatch.setattr(pg, "remove_known_gap", lambda text, cid: text + "  : [\n")
    assert pg.main(["synthetic", "--root", str(tmp_path)]) == 2
    assert (d / "cases.yaml").read_text(encoding="utf-8") == CASES_YAML
    assert not [p.name for p in d.iterdir() if p.name.startswith(".cases-promote-")]


def test_line_endings_kept(tmp_path):
    d = _bench(tmp_path)
    crlf_cases = CASES_YAML.replace("\n", "\r\n").encode("utf-8")
    (d / "cases.yaml").write_bytes(crlf_cases)
    (d / "README.md").write_bytes(README.encode("utf-8"))
    assert pg.main(["synthetic", "--root", str(tmp_path)]) == 0
    cases_bytes = (d / "cases.yaml").read_bytes()
    assert b"known_gap: \"#11\"" not in cases_bytes
    assert cases_bytes.count(b"\n") == cases_bytes.count(b"\r\n") == CASES_YAML.count("\n") - 4
    assert b"\r\n" not in (d / "README.md").read_bytes()


def test_malformed_benchmarks_exit_2(tmp_path):
    d = _bench(tmp_path)
    for cases_yaml in ("cases:\n", "cases:\n- got: 1\n  expected: 1\n"):
        (d / "cases.yaml").write_text(cases_yaml, encoding="utf-8")
        assert pg.main(["synthetic", "--root", str(tmp_path)]) == 2, cases_yaml
    (d / "cases.yaml").write_text(CASES_YAML, encoding="utf-8")
    (d / "run.py").write_text("import no_such_module_6524\n", encoding="utf-8")
    assert pg.main(["synthetic", "--root", str(tmp_path)]) == 2
    (d / "run.py").write_text("def run_case(case):\n    return {}\n", encoding="utf-8")
    assert pg.main(["synthetic", "--root", str(tmp_path)]) == 2


class _Runner:
    def __init__(self, result):
        self.result = result

    def run_case(self, case):
        return self.result


class _Obj:
    def __init__(self, passed):
        self.passed = passed


def test_case_passes_only_on_true_booleans():
    np = __import__("pytest").importorskip("numpy")
    nan = float("nan")
    for value, want in [(True, True), (False, False), (nan, False), (None, False),
                        (1, False), (np.int64(1), False), (np.float64(nan), False),
                        (np.bool_(True), True), (np.bool_(False), False), ("yes", False)]:
        assert pg.case_passes(_Runner({"passes": value}), {}, {}) is want, value
        assert pg.case_passes(_Runner(_Obj(value)), {}, {}) is want, value


def test_defaults_only_passed_to_required_second_parameter():
    seen = []

    class Optional2:
        @staticmethod
        def run_case(case, tolerance=None):
            seen.append(tolerance)
            return {"passes": True}

    class Required2:
        @staticmethod
        def run_case(case, defaults):
            seen.append(defaults)
            return {"passes": True}

    assert pg.case_passes(Optional2, {}, {"x": 1})
    assert pg.case_passes(Required2, {}, {"x": 1})
    assert seen == [None, {"x": 1}]


def test_update_score_boundaries():
    assert pg.update_score("**0 of 0 cases pass.**\n", 0, 0, []) == "**0 of 0 cases pass.**\n"
    assert pg.update_score(README, 1, 4, []) == README  # same score, no row named
    # Last row without a trailing newline, CRLF line endings, last gap promoted.
    crlf = "Intro\r\n\r\n**1 of 2 cases pass.** The 1 failure:\r\n\r\n| Case |\r\n|---|\r\n| `a` |"
    assert pg.update_score(crlf, 2, 2, ["a"]) == "Intro\r\n\r\n**2 of 2 cases pass.**\r\n"


def test_fixture_readme_clause_counts_remaining_failure(tmp_path):
    d = _bench(tmp_path)
    assert pg.main(["synthetic", "--root", str(tmp_path)]) == 0
    # 4 cases, 1 passing before, 2 promoted: 3 pass, 4 - 3 = 1 failure left.
    readme = (d / "README.md").read_text(encoding="utf-8")
    assert readme.splitlines()[2] == ("**3 of 4 cases pass.** The 1 failure is a confirmed "
                                      "discrepancy with an open issue (label `benchmark-gap`):")
    assert readme.endswith("|---|---|\n| `gap-still-fails` | #13 |\n")
