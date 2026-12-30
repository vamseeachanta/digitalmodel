"""CFD benchmark registry, its evidence records and the "validated" check (issue 4834)."""

from __future__ import annotations

import hashlib
import io
import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.openfoam import benchmark_fetch as bf
from digitalmodel.solvers.openfoam import benchmark_registry as br

ROOT = Path(__file__).resolve().parents[3]
CFD = ROOT / "docs/domains/cfd"
REGISTRY = br.load_registry(CFD / "benchmark-registry.yaml")
CASES = yaml.safe_load(
    (CFD / "cfd-programme-2026-12-cases.yaml").read_text(encoding="utf-8")
)["cases"]


def test_registry_is_consistent_and_covers_every_programme_class() -> None:
    assert br.validate_registry(REGISTRY, CASES) == []
    classes = {c["case_class"] for c in CASES}
    assert classes <= set(br.class_status(REGISTRY))
    assert len(classes) == 12


def test_every_entry_has_one_of_three_statuses() -> None:
    assert {e["status"] for e in REGISTRY["entries"]} <= {"passed", "failed", "not run"}


@pytest.mark.parametrize(
    "entry",
    [e for e in REGISTRY["entries"] if e.get("evidence")],
    ids=lambda e: e["id"],
)
def test_evidence_records_support_the_status(entry: dict) -> None:
    assert (ROOT / entry["last_run"]["record"]).is_file()
    results = br.check_evidence(entry, ROOT)
    assert results and all(r.ok for r in results), [
        r.message for r in results if not r.ok
    ]


def test_class_status_values() -> None:
    status = br.class_status(REGISTRY)
    assert status["conjugate_heat_transfer"] == "passed"  # HT-02, Nu +2.5 % and +4.7 %
    assert status["chip_cooling"] == "passed"  # HT-04 passes although HT-03 fails
    assert (
        status["natural_convection"] == "failed"
    )  # HT-01 peak velocity 21 to 24 % high
    assert status["hull_resistance"] == "not run"  # DTC on one grid only
    assert status["data_center"] == "not run"
    assert br.passed_versions(REGISTRY, "wave_loads") == {"v2312"}


def test_known_record_values() -> None:
    ht02 = json.loads(
        (CFD / "runs/ht-02-hot-water-pipe/results/results.json").read_text(
            encoding="utf-8"
        )
    )
    assert br.select(ht02, "runs[run=forced_fine].Nu_error_pct") == pytest.approx(
        4.686, abs=1e-3
    )
    ht04 = json.loads(
        (CFD / "runs/ht-04-plate-fin/results/results.json").read_text(encoding="utf-8")
    )
    assert br.select(
        ht04, ["grid_uncertainty", "5.6", "R_ja", "U_fine_pct"]
    ) == pytest.approx(1.416, abs=1e-3)


def test_select_errors() -> None:
    data = {"runs": [{"id": "a", "v": 1}, {"id": "a", "v": 2}]}
    with pytest.raises(br.RegistryError):
        br.select(data, "runs[id=a].v")
    with pytest.raises(br.RegistryError):
        br.select(data, "missing")


def test_validate_refuses_passed_without_evidence_and_wrong_status() -> None:
    reg = {
        "entries": [
            dict(REGISTRY["entries"][1], evidence=[]),
            dict(REGISTRY["entries"][4], status="validated"),
        ]
    }
    problems = br.validate_registry(reg)
    assert any("needs evidence" in p for p in problems)
    assert any("'validated' is not one of" in p for p in problems)


def test_failing_evidence_is_reported(tmp_path: Path) -> None:
    (tmp_path / "r.json").write_text(json.dumps({"err": 7.5}), encoding="utf-8")
    entry = {
        "id": "X",
        "evidence": [{"record": "r.json", "select": "err", "max_abs": 5.0, "unit": "%", "stored": "signed"}],
    }
    (result,) = br.check_evidence(entry, tmp_path)
    assert not result.ok and result.value == 7.5


@pytest.mark.parametrize(
    ("text", "refused"),
    [
        ("HT-01: the buoyancy set-up is validated.", True),
        ("HT-01: wall heat transfer is not validated.", False),
        ("HT-02: the conjugate heat exchange is validated.", False),
        ("The data-center model is validated (HT-08).", True),
        ("A validated method.", True),  # no class named
        ("HT-04 and HT-03: chip cooling is validated.", False),
        ("```\nvalidated\n```\nHT-01 text", False),
    ],
)
def test_check_report(text: str, refused: bool) -> None:
    assert bool(br.check_report(text, REGISTRY)) is refused


def test_check_report_version_and_explicit_class() -> None:
    text = "The tank sloshing response is validated."
    assert br.check_report(text, REGISTRY, {"sloshing"}) == []
    (finding,) = br.check_report(text, REGISTRY, {"sloshing"}, openfoam_version="v2606")
    assert "passed on v2312" in finding.reason
    assert (
        br.check_report(text, REGISTRY, {"propeller"})[0].reason
        == "no passed benchmark for propeller (not run)"
    )


def test_existing_cfd_run_reports_pass_the_check() -> None:
    for readme in sorted((CFD / "runs").glob("*/README.md")):
        assert br.check_report(readme.read_text(encoding="utf-8"), REGISTRY) == [], (
            readme
        )


def test_cli(tmp_path: Path, capsys: pytest.CaptureFixture[str]) -> None:
    assert br.main(["verify"]) == 0
    report = tmp_path / "r.md"
    report.write_text("HT-08 rack airflow is validated.\n", encoding="utf-8")
    assert br.main(["check-report", str(report)]) == 1
    assert "no passed benchmark for data_center (not run)" in capsys.readouterr().out


def _fake_zenodo(payload: bytes, md5: str):
    meta = {
        "files": [
            {
                "key": "case.tar.gz",
                "size": len(payload),
                "checksum": f"md5:{md5}",
                "links": {"self": "https://zenodo.org/f/case.tar.gz"},
            }
        ]
    }

    def opener(url: str):
        return io.BytesIO(
            json.dumps(meta).encode() if "/api/records/" in url else payload
        )

    return opener


def test_open_data_names_and_licences() -> None:
    assert bf.record_id("zenodo-7635861", REGISTRY) == "7635861"
    assert bf.record_id("zenodo-7035829", REGISTRY) == "7035829"
    assert {d["licence"] for d in REGISTRY["open_data"].values()} == {"CC BY 4.0"}


def test_fetch_verifies_checksums_and_stays_outside_repo(tmp_path: Path) -> None:
    payload = b"openfoam case"
    good = hashlib.md5(payload).hexdigest()  # noqa: S324
    rows = bf.fetch(
        "zenodo-7635861",
        tmp_path / "d",
        registry=REGISTRY,
        opener=_fake_zenodo(payload, good),
        repo_root=ROOT,
    )
    assert rows[0]["sha256"] == hashlib.sha256(payload).hexdigest()
    assert json.loads((tmp_path / "d/checksums.json").read_text())[0]["md5"] == good
    with pytest.raises(bf.ChecksumError):
        bf.fetch(
            "zenodo-7635861",
            tmp_path / "e",
            registry=REGISTRY,
            opener=_fake_zenodo(payload, "0" * 32),
            repo_root=ROOT,
        )
    assert not (tmp_path / "e/case.tar.gz").exists()
    with pytest.raises(ValueError, match="outside the repository"):
        bf.fetch(
            "zenodo-7635861",
            ROOT / "data-x",
            registry=REGISTRY,
            opener=_fake_zenodo(payload, good),
            repo_root=ROOT,
        )


def test_fetch_checks_pinned_sha256(tmp_path: Path) -> None:
    payload = b"x"
    reg = json.loads(json.dumps(REGISTRY))
    reg["open_data"]["zenodo-7635861"]["files_sha256"] = {"case.tar.gz": "f" * 64}
    with pytest.raises(bf.ChecksumError, match="pinned"):
        bf.fetch(
            "zenodo-7635861",
            tmp_path,
            registry=reg,
            opener=_fake_zenodo(payload, hashlib.md5(payload).hexdigest()),
            repo_root=ROOT,
        )  # noqa: S324


# #9148: max_abs checks go through the shared absolute_residual operator.
# Unit and stored form per check, read from the code that writes each record:
# HT-02 reduce.py:94 Nu_error_pct = 100 (Nu/Nu_ref - 1), signed;
# HT-02 reduce.py:89 mismatch_air_copper_pct = 100 |air + cu_o| / |air|;
# HT-04 reduce.py:88 error_pct = 100 (R / R_measured - 1), signed;
# maccamy_fuchs.py:769 force_rel_error = |F - F_ref| / F_ref;
# sloshing_2d_analysis.py:210 rel_err = |f - f_an| / f_an (rounded to 5 places).
MAX_ABS_FORMS_9148 = {
    "runs[run=free_fine].Nu_error_pct": ("%", "signed"),
    "runs[run=forced_fine].Nu_error_pct": ("%", "signed"),
    "runs[run=forced_fine].mismatch_air_copper_pct": ("%", "magnitude"),
    "runs[run=v5.6_fine].error_pct": ("%", "signed"),
    "runs[run=v8.8_fine].error_pct": ("%", "signed"),
    "runs[run=v11.5_fine].error_pct": ("%", "signed"),
    "gate.force_rel_error": ("1", "magnitude"),
    "free_decay.points[case=freedecay_hl15].rel_error": ("1", "magnitude"),
    "free_decay.points[case=freedecay_hl30].rel_error": ("1", "magnitude"),
}


def test_every_max_abs_check_records_unit_and_stored_form_9148() -> None:
    forms = {
        check["select"]: (check.get("unit"), check.get("stored"))
        for entry in REGISTRY["entries"]
        for check in entry.get("evidence") or []
        if "max_abs" in check
    }
    assert forms == MAX_ABS_FORMS_9148


def test_max_abs_uses_shared_absolute_residual_operator_9148(tmp_path: Path) -> None:
    """|-5.0 - 0| = 5.0 % is within the inclusive 5.0 % bound; 7.5 % is not."""
    (tmp_path / "r.json").write_text(json.dumps({"a": -5.0, "b": 7.5}), encoding="utf-8")
    check = {"record": "r.json", "max_abs": 5.0, "unit": "%", "stored": "signed"}
    entry = {"id": "X", "evidence": [{**check, "select": "a"}, {**check, "select": "b"}]}
    inside, outside = br.check_evidence(entry, tmp_path)
    assert inside.ok and not outside.ok
    record = inside.criterion
    assert record["status"] == "PASS"
    assert record["metric"] == {"numerator": "5", "denominator": "1"}
    assert record["criterion"]["operator"] == "absolute_residual"
    assert record["criterion"]["comparator"] == "<="
    assert record["criterion"]["limit"] == {"value": "5.0", "unit": "%"}
    assert record["reference"] == {"value": "0", "unit": "%"}
    assert outside.criterion["status"] == "FAIL"


def test_max_abs_without_unit_is_refused_9148(tmp_path: Path) -> None:
    (tmp_path / "r.json").write_text(json.dumps({"a": 1.0}), encoding="utf-8")
    entry = {"id": "X", "evidence": [{"record": "r.json", "select": "a", "max_abs": 5.0}]}
    (result,) = br.check_evidence(entry, tmp_path)
    assert not result.ok and "unit" in result.message
    registry = {"entries": [{**entry, "status": "not run", "last_run": None}]}
    assert any("unit" in p for p in br.validate_registry(registry))


@pytest.mark.parametrize("raw", ["NaN", "Infinity", "-Infinity"])
def test_max_abs_nonfinite_value_is_a_failed_check_9148(tmp_path: Path, raw: str) -> None:
    """#9148 review: json reads NaN and Infinity; they fail the check, not the run."""
    (tmp_path / "r.json").write_text('{"a": %s, "b": 1.0}' % raw, encoding="utf-8")
    check = {"record": "r.json", "max_abs": 5.0, "unit": "%", "stored": "signed"}
    entry = {"id": "X", "evidence": [{**check, "select": "a"}, {**check, "select": "b"}]}
    bad, good = br.check_evidence(entry, tmp_path)
    assert not bad.ok and "not finite" in bad.message and bad.criterion is None
    assert good.ok


def test_max_abs_integer_value_stays_exact_9148(tmp_path: Path) -> None:
    (tmp_path / "r.json").write_text(json.dumps({"a": 2**53 + 1}), encoding="utf-8")
    check = {"record": "r.json", "select": "a", "max_abs": 2**53, "unit": "1", "stored": "magnitude"}
    (result,) = br.check_evidence({"id": "X", "evidence": [check]}, tmp_path)
    assert not result.ok


@pytest.mark.parametrize("bound", [float("nan"), float("inf"), -0.05, None, True])
def test_verify_reports_invalid_max_abs_and_continues(tmp_path, capsys, bound):
    record = tmp_path / "r.json"
    record.write_text('{"err": 0.04, "other": 0.07}', encoding="utf-8")
    check = {"record": str(record), "unit": "1", "stored": "magnitude"}
    evidence = [
        {**check, "select": "err", "max_abs": bound},
        {**check, "select": "other", "max_abs": 0.05},
    ]
    entry = next(e for e in REGISTRY["entries"] if e["status"] == "passed")
    path = tmp_path / "alternate.yaml"
    path.write_text(yaml.safe_dump({"entries": [{**entry, "evidence": evidence}]}), encoding="utf-8")

    assert br.main(["--registry", str(path), "verify"]) == 1
    output = capsys.readouterr().out
    assert "err: max_abs" in output
    assert "other: |0.07| <= 0.05 1" in output
    assert "2 problem(s)" in output
