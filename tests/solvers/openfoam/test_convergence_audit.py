from __future__ import annotations

import json

from digitalmodel.solvers.openfoam.convergence_audit import audit_one, main, md_table

from .test_force_cycle_average import write_force


def test_audit_verdicts_for_settled_short_and_two_extrema(tmp_path):
    settled = write_force(tmp_path / "settled.dat", 4_000)
    short = write_force(tmp_path / "short.dat", 600)
    two_extrema = write_force(tmp_path / "two.dat", 1_800)
    assert audit_one("settled", settled, 500, 1.0, 1.0)["verdict"] in {
        "settled",
        "extrapolable",
    }
    assert audit_one("short", short, 0, 1.0, 1.0)["verdict"] == "short"
    row = audit_one("two", two_extrema, 500, 1.0, 1.0)
    assert row["n_extrema"] == 2
    assert row["verdict"] == "transient"


def test_md_table_has_one_row_per_input_and_consistent_scaling():
    rows_n = [
        {"label": "a", "rows": 10, "n_extrema": 0, "half_period": None,
         "viscous": -20.0, "cycle_change_pct": None, "aitken_total": None,
         "fit_total": None, "fit_period": None, "fit_tau": None,
         "amp_ok_at": None, "verdict": "short"}
    ]
    table_n = md_table(rows_n, 1.0)
    assert "viscous N" in table_n
    assert "-20.00" in table_n

    rows_kn = [dict(rows_n[0], label="b", viscous=-20_000.0)]
    table_kn = md_table(rows_kn, 1.0)
    assert "viscous kN" in table_kn
    assert "-20.0" in table_kn
    assert len([line for line in table_kn.splitlines()[2:] if line.startswith("|")]) == 1


def test_cli_accepts_labels_and_writes_json_and_markdown(tmp_path, capsys):
    force = write_force(tmp_path / "run.dat", 4_000)
    json_path, md_path = tmp_path / "audit.json", tmp_path / "audit.md"
    assert main([
        f"demo={force}", "--start", "500", "--json", str(json_path),
        "--md", str(md_path),
    ]) == 0
    assert json.loads(json_path.read_text())[0]["label"] == "demo"
    assert "| demo |" in md_path.read_text()
    assert "| demo |" in capsys.readouterr().out


def test_asymptote_agreement_uses_the_shared_relative_error_criterion():
    """The Aitken and fit asymptotes are compared by the shared operator (#9017)."""
    from digitalmodel.solvers.openfoam.convergence_audit import (
        ASYMPTOTE_AGREEMENT, asymptote_agreement)

    record = ASYMPTOTE_AGREEMENT.to_record()
    assert record["operator"] == "relative_error"
    assert record["comparator"] == "<"
    assert record["limit"] == {"value": "0.02", "unit": "1"}
    assert record["reference_floor"] == {"value": "1E-9", "unit": "N"}
    assert asymptote_agreement(-101.9, -100.0).status == "PASS"
    assert asymptote_agreement(-102.0, -100.0).status == "FAIL"  # strict: 2 % is not < 2 %
    assert asymptote_agreement(-102.1, -100.0).status == "FAIL"
    assert asymptote_agreement(1e-11, 0.0).status == "PASS"  # floor 1e-9 N on the fit total
    assert asymptote_agreement(None, -100.0).status == "NOT_EVALUATED"
    assert asymptote_agreement(-100.0, float("nan")).status == "NOT_EVALUATED"


def test_audit_row_records_the_agreement_provenance(tmp_path):
    settled = write_force(tmp_path / "settled.dat", 4_000)
    row = audit_one("settled", settled, 500, 1.0, 1.0)
    agreement = row["asymptote_agreement"]
    assert agreement["criterion"]["operator"] == "relative_error"
    assert agreement["status"] in {"PASS", "FAIL", "NOT_EVALUATED"}
    json.dumps(row)
