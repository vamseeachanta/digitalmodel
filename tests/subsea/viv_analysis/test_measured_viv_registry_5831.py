"""Measured-VIV dataset registry (issue #5831, step 1): every entry states its terms."""

from pathlib import Path

import yaml

REGISTRY = Path(__file__).resolve().parents[3] / "docs/domains/viv/measured-viv-datasets.yaml"
OPEN_LICENCES = {"CC BY 4.0", "CC0 1.0", "CC BY-SA 4.0", "ODC-By 1.0", "PDDL 1.0"}


def _load():
    return yaml.safe_load(REGISTRY.read_text(encoding="utf-8"))


def test_every_entry_records_source_measurement_and_terms():
    data = _load()
    ids = [d["id"] for d in data["datasets"]]
    assert len(ids) == len(set(ids))
    for d in data["datasets"]:
        for key in ("title", "publisher", "terms_page", "terms_read", "licence", "measured", "download"):
            assert d.get(key), f"{d['id']} lacks {key}"
        assert d["download"] in data["downloads"]


def test_download_allowed_only_under_a_named_open_licence():
    for d in _load()["datasets"]:
        if d["download"] == "allowed":
            assert d["licence"] in OPEN_LICENCES, d["id"]
            assert d["terms_page"].startswith("https://"), d["id"]
        else:
            assert d.get("reason"), f"{d['id']} is not downloaded but gives no reason"
