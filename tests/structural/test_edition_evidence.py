"""A result may name a standard edition only if an evidence record covers it (#1588).

The record is ``src/digitalmodel/citations/edition_evidence.yaml``. The
results checked here are the ones #1588 relabelled: the DNV-RP-C203 S-N
records and report labels, and the DNV pipeline wall-thickness results for
every edition key the strategy accepts. Labels only; no value is asserted.
"""

from __future__ import annotations

import re
import warnings
from pathlib import Path

import pytest

from digitalmodel import codes
from digitalmodel.citations.edition_evidence import (
    EditionNotEvidencedError,
    edition_record,
    edition_records,
    require_edition_evidence,
)

REPO = Path(__file__).resolve().parents[2]
LABEL = re.compile(r"(?P<standard>DNV(?:GL)?-[A-Z]{2}-[A-Z]\d{3}) \((?P<edition>\d{4})\)")


def _labels(text: str) -> list[tuple[str, str]]:
    return [(m["standard"], m["edition"]) for m in LABEL.finditer(text)]


# -- the record itself ----------------------------------------------------------


def test_every_record_points_at_files_that_exist():
    for record in edition_records():
        assert str(record["edition"]) not in record["not_checked"], record["id"]
        for item in record["evidence"] + record["files"]:
            path = item.split(" ")[0]
            if path.startswith("#"):
                continue
            assert (REPO / path).is_file(), (record["id"], path)


def test_guard_refuses_an_edition_without_a_record():
    with pytest.raises(EditionNotEvidencedError, match="no edition evidence record"):
        require_edition_evidence("DNV-RP-C203", "2021")
    with pytest.raises(EditionNotEvidencedError):
        require_edition_evidence("DNV-ST-F101", 2021)
    with pytest.raises(EditionNotEvidencedError):
        require_edition_evidence("DNV-OS-F101", "2007")


def test_guard_accepts_the_checked_editions():
    assert require_edition_evidence("DNV-RP-C203", "2011")["id"] == "dnv-rp-c203-2011-sn-tables"
    # DNV-OS-F101 and DNV-ST-F101 are one family under two designations.
    assert edition_record("DNV-ST-F101", 2013)["id"] == "dnv-os-f101-2013-table-5-3"


# -- DNV-RP-C203 results ----------------------------------------------------------


def test_sn_library_records_name_an_evidenced_edition():
    from digitalmodel.fatigue.sn_library import get_catalog

    records = [r for r in get_catalog().curves if r.standard == "DNV-RP-C203"]
    assert len(records) == 42
    for r in records:
        require_edition_evidence(r.standard, r.standard_edition)
        for standard, edition in _labels(r.note):
            require_edition_evidence(standard, edition)


def test_c203_report_labels_name_an_evidenced_edition():
    from digitalmodel.fatigue import c203_editions, fatigue_reporting
    from digitalmodel.structural.fatigue.design_code_report import _SUPPORTED_STANDARDS

    require_edition_evidence("DNV-RP-C203", c203_editions.DNV_RP_C203_RESULT_EDITION)
    texts = [fatigue_reporting._DEFAULT_STANDARD]
    texts += _SUPPORTED_STANDARDS["DNV-RP-C203"]["references"]
    found = [label for text in texts for label in _labels(text)]
    assert found
    for standard, edition in found:
        require_edition_evidence(standard, edition)


# -- DNV pipeline wall-thickness results ----------------------------------------


def _analyzer(edition):
    from digitalmodel.structural.analysis import wall_thickness as wt

    return wt.WallThicknessAnalyzer(
        wt.PipeGeometry(0.2731, 0.0159),
        wt.PipeMaterial("X65", 448e6, 531e6),
        wt.DesignLoads(internal_pressure=20e6, external_pressure=5e6),
        wt.DesignFactors(),
        code=wt.DesignCode.DNV_ST_F101,
        edition=edition,
    )


@pytest.mark.parametrize("edition", [None, 2007, 2013, 2021])
def test_f101_results_name_an_evidenced_edition(edition):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        result = _analyzer(edition).perform_analysis()
    labels = _labels(result.code_reference)
    assert labels == [("DNV-OS-F101", "2013")]
    for standard, year in labels:
        require_edition_evidence(standard, year)


def test_codes_register_f101_names_an_evidenced_edition():
    ref = codes.DNV_ST_F101
    require_edition_evidence(ref.standard, ref.edition)


@pytest.mark.parametrize("edition", [-2011, "20111", "2011 / 2024"])
def test_guard_requires_a_single_edition(edition):
    with pytest.raises(EditionNotEvidencedError):
        require_edition_evidence("DNV-RP-C203", edition)


@pytest.mark.parametrize("standard", [None, True, 0, float("nan")])
def test_guard_requires_a_standard_identifier(standard):
    with pytest.raises(EditionNotEvidencedError):
        require_edition_evidence(standard, 2011)
