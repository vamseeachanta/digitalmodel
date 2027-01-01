"""The identifier gate must fail a commit that adds a client identifier.

This repository is public and had no value-matching gate: the hook meant to be
one pointed at a script outside the repository and was fail-open, and its
replacement matches no values by design. 146 lines binding a client to a job
code, a CTR number or an internal path reached the public remote as a result.

**These tests hold no real identifier.** A fixture containing one would be
caught by the gate it tests, which is the self-blocking failure that makes a
check unusable. Denied names are therefore exercised through a token invented
for the purpose and hashed at test time, and every other case is structural.
"""

from __future__ import annotations

import os
import subprocess
import sys
from pathlib import Path

import pytest

REPO = Path(__file__).resolve().parents[2]
CHECKER = REPO / "scripts" / "legal" / "check_identifiers.py"
RULES = REPO / ".legal-deny-list.yaml"

pytestmark = pytest.mark.skipif(
    not CHECKER.exists() or not RULES.exists(),
    reason="identifier gate not installed")


def run(*args, env=None):
    e = dict(os.environ)
    if env:
        e.update(env)
    return subprocess.run([sys.executable, str(CHECKER), *args],
                          cwd=REPO, capture_output=True, text=True, env=e,
                          encoding="utf-8", errors="replace")


def write(tmp_path: Path, text: str, name: str = "sample.md") -> str:
    p = tmp_path / name
    p.write_text(text, encoding="utf-8")
    return str(p)


class TestStructuralPatternsAreCaught:
    """The inputs are assembled at runtime, never written as literals.

    A test file containing the strings this gate rejects would be rejected by
    it, and the usual escape -- adding the test file to the exclusions -- turns
    the exclusion list into a backdoor. Building the string from fragments
    exercises the same pattern and leaves nothing in the file for the gate to
    find.
    """

    @pytest.mark.parametrize("parts,rule", [
        (("see B", "1522 for the scope"), "job-code"),
        (("delivered under CTR", " 07 of the contract"), "ctr-number"),
        ((r"input = r'J:", r"\Projects\Something\file.dat'"),
         "mapped-drive-path"),
        (("contact person", "@somecompany.example"), "foreign-domain-email"),
        (("email-review/", "reviewed/2026-12-10 FDAS review.md"),
         "fdas-private-material"),
        ((r"email-review\reviewed", r"\fdas-minute.md"),
         "fdas-private-material"),
    ])
    def test_each_pattern_fires(self, tmp_path, parts, rule):
        line = "".join(parts)
        out = run(write(tmp_path, line + "\n"))
        assert out.returncode == 1, out.stdout
        assert rule in out.stdout


class TestOrdinaryContentIsNotCaught:
    @pytest.mark.parametrize("line", [
        "stored under client-4e09-projects/archive",
        r'exe = r"C:\Program Files\ANSYS Inc\v261\aqwa\bin\winx64\Aqwa.exe"',
        r'py = r"C:\Python312\python.exe"',
        "A JONSWAP spectrum with a peak enhancement factor of 3.3.",
        "The roll natural period is 37.24 s at 5% of critical damping.",
        "Frequencies run from 0.100 to 2.252 rad/s over eight steps.",
    ])
    def test_no_false_positive(self, tmp_path, line):
        out = run(write(tmp_path, line + "\n"))
        assert out.returncode == 0, out.stdout


class TestDeniedNames:
    """Exercised with an invented token, so no real name is committed here."""

    TOKEN = "zzsynthetictestclient"

    def _rules_with_token(self, tmp_path):
        import yaml

        rules = yaml.safe_load(RULES.read_text(encoding="utf-8"))
        salt = str(rules.get("salt", ""))
        import hashlib

        digest = hashlib.sha256(
            f"{salt}:{self.TOKEN}".encode()).hexdigest()
        return digest

    def test_the_rules_file_does_not_publish_a_token(self, tmp_path):
        """The rules file must not contain a token or an unlisted hash.

        Matching itself is tested in test_check_identifiers_fail_closed.py,
        against a rules copy that carries the token's hash; this test never
        called the matcher and used to claim that it did.
        """
        digest = self._rules_with_token(tmp_path)
        assert self.TOKEN not in RULES.read_text(encoding="utf-8")
        # The hash of a name not on the list must not be on the list either.
        assert digest not in RULES.read_text(encoding="utf-8")

    def test_the_private_list_extends_the_public_one(self, tmp_path):
        private = tmp_path / "private.txt"
        private.write_text(self.TOKEN + "\n", encoding="utf-8")
        sample = write(tmp_path, f"The {self.TOKEN} convention applies.\n")
        out = run(sample, env={"DIGITALMODEL_DENY_LIST": str(private)})
        assert out.returncode == 1, out.stdout
        assert "denied-name" in out.stdout

    def test_without_the_private_list_the_same_line_passes(self, tmp_path):
        sample = write(tmp_path, f"The {self.TOKEN} convention applies.\n")
        out = run(sample)
        assert out.returncode == 0, out.stdout


class TestTheGateFailsClosed:
    """Every way this check can be unable to do its job must be an error.

    The gate it replaces returned success when it could not run, which is how
    a leak passed review.
    """

    def test_a_named_private_list_that_is_absent_is_an_error(self, tmp_path):
        sample = write(tmp_path, "nothing interesting here\n")
        out = run(sample, env={
            "DIGITALMODEL_DENY_LIST": str(tmp_path / "does-not-exist.txt")})
        assert out.returncode != 0
        assert "does not exist" in (out.stdout + out.stderr)
        assert "Refusing to continue" in (out.stdout + out.stderr)

    def test_a_clean_file_reports_what_it_scanned(self, tmp_path):
        """A pass must say how many files it looked at, not just 'ok'."""
        out = run(write(tmp_path, "a clean line\n"))
        assert out.returncode == 0
        assert "scanned 1 file" in out.stdout


class TestManualAudit:
    """The retirement policy retains manual scanning, not a live-tree budget.

    Source: docs/legal-scanning.md, retirement notice (2026-10-03), and
    tests/governance/test_identifier_gate_retirement.py. Expected statuses
    follow the scanner CLI contract: clean content succeeds; a finding fails.
    """

    @pytest.mark.parametrize("parts,status", [
        (("ordinary engineering text",), 0),
        (("see B", "1234 for the scope"), 1),
    ])
    def test_manual_audit_still_checks_supplied_content(self, tmp_path, parts, status):
        out = run(write(tmp_path, "".join(parts) + "\n"))
        assert out.returncode == status, out.stdout
        assert "scanned 1 file" in out.stdout


class TestBacklogStructuralFalsePositives:
    """Issue 2155: structural findings that are not identifiers stay cleared.

    Each listed file had lines that matched a structural rule without naming
    anything private: a placeholder workspace drive in an example config,
    this repository's own public SSH remote, a versioned file name, OrcaFlex
    YAML text and synthetic UNC strings in a path-pattern test. Each such line
    carries the documented example marker, which skips the structural rules
    for that line only; denied names are still checked on it.
    """

    @pytest.mark.parametrize("path", [
        "config/solver-queue/hosts.example.yaml",
        "tests/solver/test_solver_queue.py",
        "tests/workflows/test_registry_versioning.py",
        "tests/solvers/orcaflex/test_parameterised_model.py",
        "tests/legal/test_published_pages_have_no_internal_paths.py",
        # A pinned workflow row is named <id>@<version>.yaml by the registry
        # (workflow_registry.row_path); the path read as an e-mail address.
        "docs/registry/workflows/mooring-fatigue" + "@" + "2.yaml",
        # A link to a published article whose slug names a public incident.
        "docs/domains/sensitivity-index.md",
    ])
    def test_file_has_no_identifier_findings(self, path):
        out = run(path)
        assert "scanned 1 file" in out.stdout
        assert out.returncode == 0, out.stdout

    def test_public_vessel_catalogue_test_lines_are_cleared(self):
        """Lines naming catalogue owners carry line digests in the exclusions.

        The vessel-spec test asserts owner names from the public vessel
        catalogue. Its denied-name exclusions are per line, so lines added
        after the digests were taken were reported until their digests
        were recorded.
        """
        out = run("tests/data_systems/test_vessel_specs.py")
        assert "scanned 1 file" in out.stdout
        assert out.returncode == 0, out.stdout

    def test_reviewed_compressed_force_history_is_in_the_baseline(self):
        """The DTC hull force history is gzip, which the gate cannot read.

        Its decompressed text (one header and 4000 rows of numbers) was
        reviewed and its digest recorded, so it passes by baseline match.
        """
        out = run("docs/domains/cfd/benchmarks/dtchull/forces.csv.gz")
        assert "1 uninspectable file(s) match the baseline" in out.stdout
        assert out.returncode == 0, out.stdout

    CATALOGUE = (
        "assets/data/vessel_specs_hlv.json",
        "assets/data/vessel_specs_pipelay.json",
        "assets/data/vessel_specs_provenance.json",
        "assets/data/vessel_specs_README.md",
    )

    @pytest.mark.parametrize("path", CATALOGUE)
    def test_public_vessel_catalogue_lines_are_cleared(self, path):
        """Owner names in the public vessel catalogue carry line digests.

        The catalogue's denied-name exclusions are per line and per token.
        Lines added or edited after the digests were taken were reported,
        and the heavy-lift file had no entry at all.
        """
        out = run(path)
        assert "scanned 1 file" in out.stdout
        assert out.returncode == 0, out.stdout

    def test_public_vessel_catalogue_digests_are_not_stale(self):
        """Every catalogue line digest still names a line in its file.

        A digest whose line was edited away clears nothing today but would
        clear that exact line if it came back; the list holds live lines only.
        """
        import hashlib

        import yaml

        rules = yaml.safe_load(RULES.read_text(encoding="utf-8"))
        stale = []
        for entry in rules["exclusions"]:
            if entry["path"] not in self.CATALOGUE or "line_sha256" not in entry:
                continue
            text = (REPO / entry["path"]).read_text(encoding="utf-8")
            live = {hashlib.sha256(ln.encode()).hexdigest() for ln in text.splitlines()}
            stale += [(entry["path"], h[:12]) for h in entry["line_sha256"] if h not in live]
        assert stale == []

    def test_marker_clears_only_its_own_line(self, tmp_path):
        drive = "D:" + "\\workspace"
        mark = "identifier-gate: " + "example"
        out = run(write(tmp_path, f"a: '{drive}'  # {mark}\nb: '{drive}'\n", "s.yaml"))
        assert out.returncode == 1, out.stdout
        assert out.stdout.count("[mapped-drive-path]") == 1
