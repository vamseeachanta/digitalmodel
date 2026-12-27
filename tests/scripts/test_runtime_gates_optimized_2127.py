"""Runtime evidence gates must refuse under ``python -O`` (issue #2127).

Python omits ``assert`` statements under optimization (Python Language
Reference, section 7.3). The entry points below check evidence before they
write it, so each check is an explicit raise. Every refusal test runs in a
``python -O`` subprocess with one input deliberately corrupted, and confirms
that nothing is written.
"""

import importlib.util
import os
from pathlib import Path
import subprocess
import sys
import textwrap

import pytest


ROOT = Path(__file__).resolve().parents[2]
GATED_SCRIPTS = [
    "scripts/review/results/issue-2089/replay-synthetic-example.py",
    "scripts/validation/protection_relay_probe.py",
    "scripts/capabilities/build_installation_forecast_page.py",
    "scripts/capabilities/build_dynacard_example_library.py",
]


def auditor():
    spec = importlib.util.spec_from_file_location(
        "audit_runtime_asserts", ROOT / "scripts/audit_runtime_asserts.py"
    )
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def run_optimized(tmp_path, body):
    """Run ``body`` under ``python -O``; it must print REFUSED or fail."""
    driver = tmp_path / "driver.py"
    driver.write_text(
        textwrap.dedent(
            """
            import importlib.util, sys
            from pathlib import Path
            assert False, "driver must run with assertions stripped"

            def load(relative, name):
                spec = importlib.util.spec_from_file_location(
                    name, Path(sys.argv[1]) / relative)
                module = importlib.util.module_from_spec(spec)
                sys.modules[name] = module
                spec.loader.exec_module(module)
                return module
            """
        )
        + textwrap.dedent(body),
        encoding="utf-8",
    )
    env = dict(os.environ, PYTHONPATH=str(ROOT / "src"))
    env.pop("PYTHONOPTIMIZE", None)
    return subprocess.run(
        [sys.executable, "-O", str(driver), str(ROOT), str(tmp_path)],
        capture_output=True,
        text=True,
        env=env,
        cwd=tmp_path,
        timeout=120,
    )


@pytest.mark.parametrize("relative", GATED_SCRIPTS)
def test_gated_entry_points_hold_no_assert_statements(relative):
    """The AST inventory finds no ``assert`` left in these entry points."""
    result = auditor().inventory(ROOT, [relative])
    assert result["files_scanned"] == [relative]
    assert result["assertions"] == []


def test_replay_refuses_changed_report_digest_under_optimize(tmp_path):
    """A capture whose report digest differs must not become evidence."""
    result = run_optimized(
        tmp_path,
        """
        replay = load("scripts/review/results/issue-2089/replay-synthetic-example.py",
                      "replay_2127")
        out = Path(sys.argv[2]) / "out"
        out.mkdir()
        replay.OUTPUT = out
        replay.ROOT = out
        real = replay.run_synthetic_capture

        def tampered(*args, **kwargs):
            capture = real(*args, **kwargs)
            capture["artifact_hashes"]["report"] = "0" * 64
            return capture

        replay.run_synthetic_capture = tampered
        try:
            replay.main()
        except RuntimeError as error:
            print("REFUSED", "nothing written" if not any(out.rglob("*")) else "WROTE",
                  error)
        """,
    )
    assert result.returncode == 0, result.stderr
    assert "REFUSED nothing written" in result.stdout
    assert "artifact_hashes" in result.stdout


def test_relay_probe_refuses_wrong_hand_margin_under_optimize(tmp_path):
    """Hand check: definite-time dials 2.0 s - 0.5 s = 1.5 s; 1.4 s must refuse."""
    result = run_optimized(
        tmp_path,
        """
        import hashlib
        probe = load("scripts/validation/protection_relay_probe.py", "probe_2127")
        # The evidence pin names the pre-#9074 source; pin the bytes in use so the
        # margin gate, not the digest gate, is the check under test.
        probe.SOURCE_SHA256 = hashlib.sha256(
            Path(probe.relay.__file__).read_bytes()).hexdigest()
        real = probe.relay.coordination_check

        def shifted(*args, **kwargs):
            outcome = dict(real(*args, **kwargs))
            outcome["margin_s"] = 1.4
            return outcome

        probe.relay.coordination_check = shifted
        try:
            probe.run_probes()
        except RuntimeError as error:
            print("REFUSED", error)
        """,
    )
    assert result.returncode == 0, result.stderr
    assert "REFUSED" in result.stdout and "margin_s" in result.stdout


def test_relay_probe_refuses_source_other_than_its_pin_under_optimize(tmp_path):
    """The retained probe record pins one calculation source; other bytes refuse."""
    result = run_optimized(
        tmp_path,
        """
        probe = load("scripts/validation/protection_relay_probe.py", "probe_pin_2127")
        probe.SOURCE_SHA256 = "0" * 64
        try:
            probe.run_probes()
        except RuntimeError as error:
            print("REFUSED", error)
        """,
    )
    assert result.returncode == 0, result.stderr
    assert "REFUSED" in result.stdout and "digest" in result.stdout


def test_forecast_chart_refuses_misaligned_series_under_optimize(tmp_path):
    """History must end at ``now``; a history ending at 9 s with now 10 s refuses."""
    result = run_optimized(
        tmp_path,
        """
        page = load("scripts/capabilities/build_installation_forecast_page.py",
                    "forecast_2127")
        channel = {"history": {"times": [0.0, 9.0], "values": [1.0, 2.0]},
                   "forecast": {"times": [11.0, 12.0], "values": [2.0, 3.0]},
                   "assumed_limit": None, "label": "x", "units": "kN"}
        try:
            page.chart(channel, 10.0)
        except RuntimeError as error:
            print("REFUSED", error)
        """,
    )
    assert result.returncode == 0, result.stderr
    assert "REFUSED" in result.stdout and "now" in result.stdout


def test_dynacard_library_refuses_duplicate_ids_under_optimize(tmp_path):
    """Two cards with one id must not be written to the library file."""
    result = run_optimized(
        tmp_path,
        """
        library = load("scripts/capabilities/build_dynacard_example_library.py",
                       "dynacard_2127")
        target = Path(sys.argv[2]) / "out" / "cards.json"
        library._DATA = target
        card = {"id": "same", "source": "synthetic"}
        library.synthetic_cards = lambda: [dict(card), dict(card)]
        library.measured_cards = lambda: []
        library.digitized_cards = lambda: []
        try:
            library.main()
        except RuntimeError as error:
            print("REFUSED", "nothing written" if not target.exists() else "WROTE",
                  error)
        """,
    )
    assert result.returncode == 0, result.stderr
    assert "REFUSED nothing written duplicate example-card ids" in result.stdout
