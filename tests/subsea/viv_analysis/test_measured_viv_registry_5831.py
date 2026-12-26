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


def test_terms_quotes_are_verbatim_text_not_references():
    # A quote is an extract of the publisher's page; summaries and shared terms
    # go in terms_note / terms_quote_from instead.
    data = _load()
    ids = {d["id"]: d for d in data["datasets"]}
    for d in data["datasets"]:
        assert "each file" not in d.get("terms_quote", ""), d["id"]
        assert not d.get("terms_quote", "").startswith("same "), d["id"]
        ref = d.get("terms_quote_from")
        if ref:
            assert "terms_quote" not in d, d["id"]
            assert ids[ref].get("terms_quote") and ids[ref]["terms_page"] == d["terms_page"], d["id"]
    assert ids["gla-1412"]["terms_quote"] == "Visible to: Anyone File size: 3GB License: CC BY 4.0"


def test_no_internal_workflow_text_in_the_public_registry():
    text = REGISTRY.read_text(encoding="utf-8").lower()
    for word in ("harness", "owner", "desk"):
        assert word not in text, word


def test_dhl03_accelerometers_are_three_channels_at_two_locations():
    # Round 5 review, point 4: DHL03 notes columns 69-71 give a y channel at
    # 3.44 m and x and y channels at 5.59 m, not "two accelerometers".
    entry = next(e for e in _load()["datasets"] if e["id"] == "mit-viv-dhl03")
    assert "two internal accelerometers" not in entry["measured"]
    assert "three channels at two locations" in entry["measured"]


def test_every_entry_states_what_excited_the_riser():
    # Measured against predicted damage needs a riser in a current. Glasgow 1412
    # is a jumper in air with gas and liquid flowing inside it (its README gives
    # gas and liquid superficial velocities), so it cannot be that case.
    for d in _load()["datasets"]:
        assert d.get("excitation"), f"{d['id']} lacks excitation"
        assert d.get("fit_for_current_viv_comparison") in ("yes", "no"), d["id"]
    gla = next(e for e in _load()["datasets"] if e["id"] == "gla-1412")
    assert "internal" in gla["excitation"]
    assert gla["fit_for_current_viv_comparison"] == "no"


def test_worked_example_does_not_offer_glasgow_as_the_reproduction_route():
    page = (REGISTRY.parent / "viv-digital-twin-worked-example.md").read_text(encoding="utf-8")
    assert "fits the acceleration route better" not in page
    assert "internal" in page.split("## Still open on #5831")[1]
