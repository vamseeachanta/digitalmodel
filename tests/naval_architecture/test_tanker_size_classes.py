# ABOUTME: Tests for the packaged oil tanker size-class table and its dwt lookup.
# ABOUTME: Checks sources, units, range order, per-scheme overlap and canal limits.
"""Tanker size classes: load, validate and look up by deadweight."""

from __future__ import annotations

import copy
from importlib import resources

import pytest
import yaml

from digitalmodel.naval_architecture import (
    get_tanker_size_class,
    load_tanker_size_classes,
    tanker_classes_for_dwt,
)
from digitalmodel.naval_architecture.tanker_size_classes import (
    CLASS_QUANTITY_FIELDS,
    parse_tanker_size_classes,
)

EXPECTED_CLASSES = {
    "ulcc",
    "vlcc",
    "suezmax",
    "aframax",
    "lr2",
    "lr1",
    "panamax",
    "mr",
    "mr1",
    "mr2",
    "handysize",
    "gp",
}


@pytest.fixture(scope="module")
def db():
    return load_tanker_size_classes()


@pytest.fixture(scope="module")
def raw_payload():
    resource = resources.files("digitalmodel.naval_architecture.data").joinpath(
        "tanker_size_classes.yml"
    )
    with resource.open("r", encoding="utf-8") as stream:
        return yaml.safe_load(stream)


def _sourced(values):
    return [q for q in values if q.status == "SOURCED"]


class TestLoadAndValidate:
    def test_all_expected_classes_present(self, db):
        assert {c.key for c in db.classes} == EXPECTED_CLASSES

    def test_units_declared_for_every_quantity_field(self, db):
        units = db.meta["units"]
        for name in CLASS_QUANTITY_FIELDS:
            assert units.get(name), name

    def test_sources_have_bibliographic_fields(self, db):
        assert {"eia_2014_afra", "man_2021_tankers", "acp_n1_2026"} <= set(db.sources)
        for src in db.sources.values():
            assert src.title and src.publisher and src.year >= 1900
            assert src.url.startswith("https://")

    def test_every_value_has_a_known_source_and_kind(self, db):
        for owner, name, q in db.all_quantities():
            assert q.kind in ("limit", "typical"), (owner, name)
            if q.status == "SOURCED":
                assert q.source in db.sources, (owner, name)
            else:
                assert q.status == "ASSUMED" and q.source is None, (owner, name)

    def test_ranges_ordered_and_positive(self, db):
        for owner, name, q in db.all_quantities():
            assert 0 < q.min <= q.max, (owner, name, q)

    def test_constraint_and_trade_text_cite_sources(self, db):
        for c in db.classes:
            for block in (c.governing_constraint, c.typical_trades):
                assert block["text"].strip()
                assert block["source"] in db.sources, c.key
            ref = c.governing_constraint.get("limit_ref")
            assert ref is None or ref in db.canal_limits

    def test_plain_text_style(self, raw_payload):
        text = yaml.safe_dump(raw_payload, allow_unicode=True)
        assert "—" not in text and "–" not in text
        assert " we " not in f" {text.lower()} "


class TestSchemes:
    def test_afra_scale_bands_match_eia_chart(self, db):
        bands = sorted(
            (q.min, q.max, c.key)
            for c in db.classes
            for q in _sourced(c.dwt_t)
            if q.scheme == "afra_scale"
        )
        assert bands == [
            (10_000, 25_000, "gp"),
            (25_000, 45_000, "mr"),
            (45_000, 80_000, "lr1"),
            (80_000, 160_000, "lr2"),
            (160_000, 320_000, "vlcc"),
            (320_000, 550_000, "ulcc"),
        ]
        for q in (q for c in db.classes for q in c.dwt_t if q.scheme == "afra_scale"):
            assert q.kind == "limit" and q.source == "eia_2014_afra"

    @pytest.mark.parametrize("scheme", ["afra_scale", "man_2021_table1"])
    def test_bands_within_a_scheme_do_not_overlap(self, db, scheme):
        bands = sorted(
            (q.min, q.max) for c in db.classes for q in c.dwt_t if q.scheme == scheme
        )
        assert len(bands) >= 6
        for (_, hi_a), (lo_b, _) in zip(bands, bands[1:]):
            assert lo_b >= hi_a

    def test_man_table1_order(self, db):
        order = [
            key
            for _, key in sorted(
                (q.min, c.key)
                for c in db.classes
                for q in c.dwt_t
                if q.scheme == "man_2021_table1"
            )
        ]
        assert order == [
            "gp",
            "handysize",
            "mr1",
            "mr2",
            "panamax",
            "aframax",
            "suezmax",
            "vlcc",
        ]

    def test_overlap_is_rejected_on_load(self, raw_payload):
        bad = copy.deepcopy(raw_payload)
        mr = next(c for c in bad["classes"] if c["key"] == "mr")
        afra = next(q for q in mr["dwt_t"] if q.get("scheme") == "afra_scale")
        afra["max"] = 50_000
        with pytest.raises(ValueError, match="overlap"):
            parse_tanker_size_classes(bad)

    def test_reversed_range_is_rejected(self, raw_payload):
        bad = copy.deepcopy(raw_payload)
        bad["classes"][0]["dwt_t"][0].update(min=600_000, max=320_000)
        with pytest.raises(ValueError, match="exceeds max"):
            parse_tanker_size_classes(bad)

    def test_unknown_source_is_rejected(self, raw_payload):
        bad = copy.deepcopy(raw_payload)
        bad["classes"][0]["dwt_t"][0]["source"] = "nowhere"
        with pytest.raises(ValueError, match="unknown source"):
            parse_tanker_size_classes(bad)

    def test_assumed_value_with_source_is_rejected(self, raw_payload):
        bad = copy.deepcopy(raw_payload)
        bad["classes"][0]["dwt_t"][0]["status"] = "ASSUMED"
        with pytest.raises(ValueError, match="ASSUMED"):
            parse_tanker_size_classes(bad)


class TestDwtLookup:
    @pytest.mark.parametrize(
        ("dwt", "expected"),
        [
            (100_000, ["aframax", "lr2"]),
            (300_000, ["vlcc"]),
            (400_000, ["ulcc"]),
            (150_000, ["suezmax", "lr2"]),
            (70_000, ["lr1", "panamax"]),
            (50_000, ["lr1", "mr", "mr2"]),
        ],
    )
    def test_all_schemes(self, dwt, expected):
        assert sorted(tanker_classes_for_dwt(dwt)) == sorted(expected)

    @pytest.mark.parametrize(
        ("dwt", "scheme", "expected"),
        [
            (100_000, "afra_scale", ["lr2"]),
            (30_000, "afra_scale", ["mr"]),
            (30_000, "man_2021_table1", ["handysize"]),
            (140_000, "man_2021_table1", ["suezmax"]),
            (
                25_000,
                "afra_scale",
                ["mr"],
            ),  # half-open band: edge belongs to the upper class
            (
                180_000,
                "man_2021_table1",
                [],
            ),  # MAN Table 1 gap between Suezmax and VLCC
        ],
    )
    def test_single_scheme(self, dwt, scheme, expected):
        assert tanker_classes_for_dwt(dwt, scheme=scheme) == expected

    @pytest.mark.parametrize("dwt", [5_000, 600_000])
    def test_outside_all_bands(self, dwt):
        assert tanker_classes_for_dwt(dwt) == []

    @pytest.mark.parametrize("dwt", [0, -1, float("nan")])
    def test_invalid_dwt(self, dwt):
        with pytest.raises(ValueError):
            tanker_classes_for_dwt(dwt)

    def test_limit_kind_only_uses_afra_scale(self):
        assert tanker_classes_for_dwt(100_000, kinds=("limit",)) == ["lr2"]

    def test_alias_lookup(self):
        assert get_tanker_size_class("VLCC").key == "vlcc"
        assert get_tanker_size_class("Handymax").key == "mr1"
        assert get_tanker_size_class("Intermediate").key == "gp"
        with pytest.raises(KeyError):
            get_tanker_size_class("capesize")


class TestCanalLimits:
    def _one(self, db, limit, field):
        values = db.canal_limits[limit][field]
        return values[0]

    def test_panama_limits_from_acp_notice(self, db):
        beam = self._one(db, "panamax_locks", "beam_m")
        draft = self._one(db, "panamax_locks", "draft_tfw_m")
        assert (beam.min, beam.source, beam.kind) == (32.31, "acp_n1_2026", "limit")
        assert (draft.min, draft.source) == (12.04, "acp_n1_2026")
        neo = db.canal_limits["neopanamax_locks"]
        assert (
            neo["loa_m"][0].min,
            neo["beam_m"][0].min,
            neo["draft_tfw_m"][0].min,
        ) == (
            370.33,
            51.25,
            15.24,
        )

    def test_panamax_typical_beam_fits_original_locks(self, db):
        limit = self._one(db, "panamax_locks", "beam_m").max
        for q in _sourced(db.get("panamax").quantities["beam_m"]):
            assert q.max <= limit

    def test_suezmax_typical_section_within_suez_limit(self, db):
        suez = db.get("suezmax")
        area_limit = self._one(db, "suez_canal", "cross_section_m2").max
        beam = max(q.max for q in _sourced(suez.quantities["beam_m"]))
        draft = max(q.max for q in _sourced(suez.quantities["scantling_draft_m"]))
        assert beam * draft <= area_limit  # 50 m x 18 m = 900 m2 against about 1,005 m2

    def test_vlcc_typical_section_exceeds_suez_limit(self, db):
        vlcc = db.get("vlcc")
        area_limit = self._one(db, "suez_canal", "cross_section_m2").max
        beam = vlcc.quantities["beam_m"][0].min
        draft = vlcc.quantities["scantling_draft_m"][0].min
        assert beam * draft > area_limit
