"""The prior native QA record agrees in the case table and the report (#2625 item 9).

case-table.yml records a historical native attempt (error 27 at a retired
revision) whose source record is not retained; analysis.html counted zero
native runs without saying the count covers only the regenerated inputs.
Both statements are qualified so they no longer contradict each other.
Reporting tests only; no engineering value is asserted.
"""

import re
from pathlib import Path

import yaml

CAMPAIGN = (
    Path(__file__).resolve().parents[3]
    / "docs/domains/pipeline-installation/slay-campaign"
)
NOT_RETAINED = "source record is not retained in this repository"


def _prior() -> dict:
    table = yaml.safe_load((CAMPAIGN / "case-table.yml").read_text(encoding="utf-8"))
    return table["static_equilibrium_screen"]["previous_native_qa"]["d0-t0"]


def _report() -> str:
    html = (CAMPAIGN / "analysis.html").read_text(encoding="utf-8")
    return " ".join(re.sub(r"<[^>]+>", " ", html).split())


def test_report_counts_cover_regenerated_inputs_and_name_the_prior_attempt():
    prior = _prior()
    report = _report()
    assert "Native runs attempted on the regenerated inputs: 0" in report
    assert prior["revision"][:10] in report
    assert f"error {prior['error_code']}" in report
    assert NOT_RETAINED in report


def test_case_table_qualifies_the_prior_source_and_points_to_the_report():
    prior = _prior()
    source = " ".join(prior["source"].split())
    assert NOT_RETAINED in source
    assert "accessible" not in source
    assert "analysis.html" in source
    assert prior["required_readings_available"] is False
