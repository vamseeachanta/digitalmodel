"""AqwaUtilities classes a licence denial as its own failure kind (#7050).

No licensed solver runs: ``subprocess.run`` is replaced by synthetic output.
"""
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.hydrodynamics.aqwa import qa_gates
from digitalmodel.hydrodynamics.aqwa.aqwa_utilities import AqwaUtilities

ALLOW = {"execution": {"allow_solver": True}}
DENIAL = "FlexNet Licensing error: License server machine is down"


def _run(monkeypatch, tmp_path, *, returncode=0, stdout="", stderr="",
         mes=None, lis=None):
    utility = AqwaUtilities()
    monkeypatch.setattr(utility, "get_aqwa_exe", lambda cfg: "unused")
    source = tmp_path / "input.dat"
    source.write_text("synthetic")

    def simulated_run(*args, **kwargs):
        if mes is not None:
            source.with_suffix(".MES").write_text(mes)
        if lis is not None:
            source.with_suffix(".LIS").write_text(lis)
        return SimpleNamespace(returncode=returncode, stdout=stdout, stderr=stderr)

    monkeypatch.setattr(
        "digitalmodel.hydrodynamics.aqwa.aqwa_utilities.subprocess.run",
        simulated_run)
    return utility.run_aqwa_analysis_as_subprocess(ALLOW, str(source))


@pytest.mark.parametrize("where", ["stdout", "stderr", "mes"])
def test_licence_denial_with_exit_zero_is_licence_kind(monkeypatch, tmp_path, where):
    streams = {"stdout": "", "stderr": "", "mes": "run started"}
    streams[where] = DENIAL
    result = _run(monkeypatch, tmp_path, **streams)
    assert result["returncode"] == 0
    assert result["failure_kind"] == "license"
    label = {"stdout": "stdout", "stderr": "stderr", "mes": "MES"}[where]
    assert result["license_failure"].startswith(f"AQWA {label} reported")
    assert "FlexNet Licensing error" in result["license_failure"]


def test_licence_denial_outranks_nonzero_exit(monkeypatch, tmp_path):
    result = _run(monkeypatch, tmp_path, returncode=3,
                  stdout="Unable to check out a licence for AQWA")
    assert result["failure_kind"] == "license"


def test_other_failure_is_solver_error(monkeypatch, tmp_path):
    result = _run(monkeypatch, tmp_path, returncode=7, stdout="captured",
                  mes="**** ERROR **** seeded")
    assert result["failure_kind"] == "solver_error"
    assert result["license_failure"] is None


@pytest.mark.parametrize("mes", [None, "", "  \n"])
def test_missing_or_empty_mes_is_solver_error(monkeypatch, tmp_path, mes):
    result = _run(monkeypatch, tmp_path, mes=mes)
    assert result["mes_status"] in {"MISSING", "EMPTY"}
    assert result["failure_kind"] == "solver_error"


def test_clean_run_has_no_failure_kind_and_passes_gate(monkeypatch, tmp_path):
    lis = "HYDRODYNAMIC PARAMETERS FOR STRUCTURE 1\n"
    result = _run(monkeypatch, tmp_path, stdout="AQWA finished",
                  mes="normal termination", lis=lis)
    assert result["mes_status"] == "PASS"
    assert result["failure_kind"] is None
    assert result["license_failure"] is None
    result["expected_body_count"] = 1
    assert qa_gates.validate_native_result(result)["decision"] == "PASS"


def test_stale_mes_denial_is_not_read_as_this_run(monkeypatch, tmp_path):
    source = tmp_path / "input.dat"
    source.with_suffix(".MES").write_text(DENIAL)
    result = _run(monkeypatch, tmp_path, stdout="AQWA finished")
    assert result["mes_status"] == "STALE"
    assert result["failure_kind"] == "solver_error"
    assert result["license_failure"] is None


SERIAL_FALLBACK = "I? No parallel licenses available - Continue in serial"


@pytest.mark.parametrize("where", ["stdout", "stderr", "mes", "lis"])
def test_serial_fallback_is_not_a_licence_failure(monkeypatch, tmp_path, where):
    """#7078 after-merge read: AQWA's serial fall-back is information."""
    streams = {"stdout": "AQWA finished", "stderr": "", "mes": "normal termination",
               "lis": None}
    streams[where] = f"{streams[where] or ''}\n {SERIAL_FALLBACK}\n"
    result = _run(monkeypatch, tmp_path, **streams)
    assert result["license_failure"] is None
    assert result["failure_kind"] is None
    assert result["mes_status"] == "PASS"


def test_real_denial_after_serial_fallback_is_licence_kind(monkeypatch, tmp_path):
    result = _run(monkeypatch, tmp_path,
                  stdout=f"{SERIAL_FALLBACK}\nE!THERE IS NO LICENCE AVAILABLE FOR AQWA\n",
                  mes="normal termination")
    assert result["failure_kind"] == "license"
    assert result["license_failure"].endswith("'NO LICENCE'")


LIS_BODY = "HYDRODYNAMIC PARAMETERS FOR STRUCTURE 1\n"


@pytest.mark.parametrize("mes", ["Unable to check out a licence for AQWA", DENIAL])
def test_mes_denial_is_found_when_this_run_also_writes_the_lis(monkeypatch, tmp_path, mes):
    """#7480 after-merge read, point 1: a fresh LIS must not replace the MES text."""
    result = _run(monkeypatch, tmp_path, stdout="AQWA finished", mes=mes, lis=LIS_BODY)
    assert result["failure_kind"] == "license"
    assert result["license_failure"].startswith("AQWA MES reported")
    assert result["body_count"] == 1


def test_lis_denial_is_labelled_lis_not_mes(monkeypatch, tmp_path):
    result = _run(monkeypatch, tmp_path, stdout="AQWA finished",
                  mes="normal termination", lis=f"{LIS_BODY}no licence check\n")
    assert result["mes_status"] == "PASS"
    assert result["failure_kind"] == "license"
    assert result["license_failure"] == "AQWA LIS reported a licence failure: 'no licence'"


def test_stale_lis_denial_is_not_read_as_this_run(monkeypatch, tmp_path):
    source = tmp_path / "input.dat"
    source.with_suffix(".LIS").write_text(f"{LIS_BODY}{DENIAL}\n")
    result = _run(monkeypatch, tmp_path, stdout="AQWA finished", mes="normal termination")
    assert result["failure_kind"] is None
    assert result["license_failure"] is None
    assert result["body_count"] is None


@pytest.mark.parametrize("flag", [np.True_, 1, np.int64(1), 1.0, float("nan"), "true",
                                  None, np.timedelta64(1, "s"), 1 + 0j])
def test_allow_solver_accepts_only_the_python_true(monkeypatch, tmp_path, flag):
    utility = AqwaUtilities()
    monkeypatch.setattr(
        "digitalmodel.hydrodynamics.aqwa.aqwa_utilities.subprocess.run",
        lambda *a, **k: pytest.fail("solver launched"))
    with pytest.raises(ValueError, match="Native execution is disabled"):
        utility.run_aqwa_analysis_as_subprocess(
            {"execution": {"allow_solver": flag}}, str(tmp_path / "input.dat"))


@pytest.mark.parametrize("process", [None, "", float("nan"), np.int64(0), True, "detached"])
def test_unknown_process_mode_is_refused(monkeypatch, tmp_path, process):
    utility = AqwaUtilities()
    monkeypatch.setattr(
        "digitalmodel.hydrodynamics.aqwa.aqwa_utilities.subprocess.run",
        lambda *a, **k: pytest.fail("solver launched"))
    with pytest.raises(ValueError, match="Detached execution"):
        utility.run_aqwa_analysis_as_subprocess(ALLOW, str(tmp_path / "input.dat"), process)
