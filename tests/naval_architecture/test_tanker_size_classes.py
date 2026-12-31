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
        assert len(values) == 1, (limit, field)
        return next(iter(values))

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


class TestReviewRegressions:
    def test_only_tanker_governing_loa_is_numeric_limit(self, db):
        values = db.canal_limits["panamax_locks"]["loa_m"]
        assert len(values) == 1
        assert {(q.min, q.max, q.locator) for q in values} == {
            (289.6, 289.6, "2.a(1)(a)")
        }
        assert "950 feet" in values[0].note
        assert "294.43 m (966 feet)" in values[0].note
        assert "294.13 m (965 feet)" in values[0].note

    def test_former_suez_section_is_context_only(self, db):
        values = db.canal_limits["suez_canal"]["cross_section_m2"]
        assert {(q.min, q.max) for q in values} == {(1005.0, 1005.0)}
        assert "820 m2" in values[0].note
        for _, name, q in db.all_quantities():
            if q.source == "man_2021_tankers" and name in (
                "cross_section_m2", "example_max_draft_at_beam_50m_m"
            ):
                assert "not current transit limits" in q.note

    @pytest.mark.parametrize("block", ["governing_constraint", "typical_trades"])
    @pytest.mark.parametrize("status", ["sourced", "VERIFIED", "typo", None])
    def test_text_rejects_unknown_status(self, raw_payload, block, status):
        bad = copy.deepcopy(raw_payload)
        bad["classes"][0][block]["status"] = status
        with pytest.raises(ValueError, match="status must be"):
            parse_tanker_size_classes(bad)

    @pytest.mark.parametrize("block", ["governing_constraint", "typical_trades"])
    def test_assumed_text_cannot_cite_source(self, raw_payload, block):
        bad = copy.deepcopy(raw_payload)
        bad["classes"][0][block]["status"] = "ASSUMED"
        with pytest.raises(ValueError, match="ASSUMED value must not cite a source"):
            parse_tanker_size_classes(bad)

    @pytest.mark.parametrize(
        ("path", "old_key", "typo"),
        [
            (("classes", 0), "beam_m", "beam"),
            (("classes", 0, "dwt_t", 0), "scheme", "schem"),
            (("sources", 0), "publisher", "publiser"),
            (("canal_limits", "panamax_locks"), "beam_m", "beam"),
            (("classes", 0, "governing_constraint"), "source", "sorce"),
        ],
    )
    def test_unknown_keys_rejected(self, raw_payload, path, old_key, typo):
        bad = copy.deepcopy(raw_payload)
        target = bad
        for key in path:
            target = target[key]
        target[typo] = target.pop(old_key)
        with pytest.raises(ValueError, match=f"unknown keys.*{typo}"):
            parse_tanker_size_classes(bad)

    @pytest.fixture
    def assumed_yaml(self, raw_payload, tmp_path):
        # A small caller-supplied YAML fixture with one source-free assumed band.
        payload = {
            "meta": copy.deepcopy(raw_payload["meta"]),
            "classes": [{
                "key": "assumed_band",
                "dwt_t": [{"min": 10000, "max": 20000,
                           "kind": "typical", "status": "ASSUMED"}],
                "governing_constraint": {"text": "Not established.", "status": "ASSUMED"},
                "typical_trades": {"text": "Not established.", "status": "ASSUMED"},
            }],
        }
        path = tmp_path / "assumed.yml"
        path.write_text(yaml.safe_dump(payload), encoding="utf-8")
        return path

    @pytest.mark.parametrize("include_assumed", [False, True])
    def test_assumed_band_opt_in(self, assumed_yaml, include_assumed):
        loaded = load_tanker_size_classes(assumed_yaml)
        assert loaded.classes_for_dwt(15000, include_assumed=include_assumed) == (
            ["assumed_band"] if include_assumed else []
        )
        assert loaded.classes_for_dwt(15000) == []

    @pytest.mark.parametrize(
        ("path", "value", "message"),
        [
            (("classes", 0, "dwt_t", 0, "kind"), "other", "kind must be"),
            (("classes", 0, "dwt_t", 0, "scheme"), "other", "unknown scheme"),
            (("classes", 0, "dwt_t", 0, "status"), "other", "status must be"),
            (("classes", 0, "dwt_t", 0, "min"), 0, "values must be positive"),
            (("classes", 0, "dwt_t", 0, "max"), -1, "values must be positive"),
            (("classes", 0, "dwt_t", 0, "min"), "bad", "numeric min and max"),
            (("classes", 0, "dwt_t", 0), None, "quantity must be a mapping"),
            (("classes", 0, "dwt_t"), {}, "expected a list"),
            (("classes", 0, "dwt_t"), None, "at least one dwt_t"),
            (("classes", 1, "key"), "ulcc", "key missing or duplicated"),
            (("sources", 1, "id"), "eia_2014_afra", "duplicate source id"),
            (("meta", "units"), {}, "meta.units missing"),
            (("classes", 0, "governing_constraint", "limit_ref"), "other", "unknown limit_ref"),
            (("classes", 0, "governing_constraint", "text"), " ", "text is required"),
            (("classes", 0, "governing_constraint", "source"), "other", "unknown source"),
            (("sources", 0), "bad", "sources\\[0\\].*mapping"),
            (("classes", 0), "bad", "classes\\[0\\].*mapping"),
            (("canal_limits", "panamax_locks"), "bad", "panamax_locks.*mapping"),
            (("sources", 0, "year"), "bad", "sources\\[0\\].*year"),
        ],
    )
    def test_invalid_payloads(self, raw_payload, path, value, message):
        bad = copy.deepcopy(raw_payload)
        target = bad
        for key in path[:-1]:
            target = target[key]
        target[path[-1]] = value
        with pytest.raises(ValueError, match=message):
            parse_tanker_size_classes(bad)

    @pytest.mark.parametrize("key", ["id", "title", "publisher", "year", "url"])
    def test_source_required_fields(self, raw_payload, key):
        bad = copy.deepcopy(raw_payload)
        del bad["sources"][0][key]
        with pytest.raises(ValueError, match=f"{key} is required"):
            parse_tanker_size_classes(bad)

    def test_missing_numeric_endpoint(self, raw_payload):
        bad = copy.deepcopy(raw_payload)
        del bad["classes"][0]["dwt_t"][0]["max"]
        with pytest.raises(ValueError, match="numeric min and max"):
            parse_tanker_size_classes(bad)

    def test_missing_dwt_field(self, raw_payload):
        bad = copy.deepcopy(raw_payload)
        del bad["classes"][0]["dwt_t"]
        with pytest.raises(ValueError, match="at least one dwt_t"):
            parse_tanker_size_classes(bad)

    @pytest.mark.parametrize("payload", [None, [], "bad", 1])
    def test_non_mapping_payload(self, payload):
        with pytest.raises(ValueError, match="YAML mapping"):
            parse_tanker_size_classes(payload)

    def test_broken_yaml_caller_path(self, tmp_path):
        path = tmp_path / "broken.yml"
        path.write_text("classes: [", encoding="utf-8")
        with pytest.raises(yaml.YAMLError):
            load_tanker_size_classes(path)

    @pytest.mark.parametrize("name", ["draft_tfw_m", "example_max_draft_at_beam_50m_m", "cross_section_m2"])
    def test_canal_units_required(self, raw_payload, name):
        assert name in raw_payload["meta"]["units"]
        bad = copy.deepcopy(raw_payload)
        del bad["meta"]["units"][name]
        with pytest.raises(ValueError, match="meta.units missing"):
            parse_tanker_size_classes(bad)

    @pytest.mark.parametrize("alias", ["VLCC", "vlcc", "lr2"])
    def test_alias_collisions_rejected(self, raw_payload, alias):
        bad = copy.deepcopy(raw_payload)
        bad["classes"][0]["aliases"].append(alias)
        with pytest.raises(ValueError, match="duplicate class key or alias"):
            parse_tanker_size_classes(bad)

    @pytest.mark.parametrize("dwt", ["100000", True, None, float("inf"), -float("inf")])
    def test_non_real_or_nonfinite_dwt(self, db, dwt):
        with pytest.raises(ValueError, match="positive finite real"):
            db.classes_for_dwt(dwt)

    @pytest.mark.parametrize(("scheme", "dwt"), [("afra_scale", 550000), ("man_2021_table1", 320000)])
    def test_uppermost_edge_excluded(self, db, scheme, dwt):
        assert db.classes_for_dwt(dwt, scheme=scheme) == []


class TestInputValidation:
    @pytest.mark.parametrize(
        ("path", "old_key", "typo"),
        [
            ((), "classes", "class"),
            ((), "classes", "Classes"),
            ((), "canal_limits", "canal_limit"),
            (("meta",), "schemes", "scheme"),
        ],
    )
    def test_caller_file_rejects_unknown_keys(
        self, raw_payload, tmp_path, path, old_key, typo
    ):
        bad = copy.deepcopy(raw_payload)
        target = bad
        for key in path:
            target = target[key]
        target[typo] = target.pop(old_key)
        file = tmp_path / "unknown-key.yml"
        file.write_text(yaml.safe_dump(bad), encoding="utf-8")
        with pytest.raises(ValueError, match=f"unknown keys.*{typo}"):
            load_tanker_size_classes(file)

    @pytest.mark.parametrize("path", [("meta",), ("meta", "units"), ("meta", "schemes")])
    @pytest.mark.parametrize("value", [[], ["bad"], "bad", None])
    def test_metadata_requires_mappings(self, raw_payload, path, value):
        bad = copy.deepcopy(raw_payload)
        target = bad
        for key in path[:-1]:
            target = target[key]
        target[path[-1]] = value
        with pytest.raises(ValueError, match=rf"{'.'.join(path)}: expected a mapping"):
            parse_tanker_size_classes(bad)

    @pytest.mark.parametrize("value", [[], None])
    def test_classes_cannot_be_empty(self, raw_payload, value):
        bad = copy.deepcopy(raw_payload)
        bad["classes"] = value
        with pytest.raises(ValueError, match="at least one class"):
            parse_tanker_size_classes(bad)

    def test_classes_cannot_be_missing(self, raw_payload):
        bad = copy.deepcopy(raw_payload)
        del bad["classes"]
        with pytest.raises(ValueError, match="at least one class"):
            parse_tanker_size_classes(bad)

    @pytest.mark.parametrize("lookup", ["database", "wrapper"])
    @pytest.mark.parametrize(
        ("kwargs", "message"),
        [
            ({"scheme": "afra"}, "unknown scheme"),
            ({"kinds": ("limits",)}, "unknown kind"),
            ({"kinds": "limit"}, "kinds.*string"),
            ({"kinds": None}, "kinds.*iterable"),
        ],
    )
    def test_lookup_rejects_invalid_filters(self, db, lookup, kwargs, message):
        function = db.classes_for_dwt if lookup == "database" else tanker_classes_for_dwt
        with pytest.raises(ValueError, match=message):
            function(100_000, **kwargs)

    def test_lookup_accepts_generator_and_empty_kinds(self, db):
        assert db.classes_for_dwt(100_000, kinds=(k for k in ["limit"])) == ["lr2"]
        assert db.classes_for_dwt(100_000, kinds=()) == []

    @pytest.mark.parametrize("aliases", ["VLCC", [1], [None], [""], ["  "], None])
    def test_aliases_require_list_of_nonempty_strings(self, raw_payload, aliases):
        bad = copy.deepcopy(raw_payload)
        bad["classes"][0]["aliases"] = aliases
        with pytest.raises(ValueError, match="aliases.*list of non-empty strings"):
            parse_tanker_size_classes(bad)

    @pytest.mark.parametrize("endpoint", ["min", "max"])
    @pytest.mark.parametrize("value", [True, False, "100", float("inf"), -float("inf"), float("nan")])
    def test_quantity_endpoints_require_finite_real_numbers(
        self, raw_payload, endpoint, value
    ):
        bad = copy.deepcopy(raw_payload)
        bad["classes"][0]["dwt_t"][0][endpoint] = value
        with pytest.raises(ValueError, match="numeric min and max.*finite.*real"):
            parse_tanker_size_classes(bad)

    def test_uppercase_key_without_alias_is_found(self, raw_payload):
        payload = copy.deepcopy(raw_payload)
        payload["classes"][0].update(key="ULCC", aliases=[])
        loaded = parse_tanker_size_classes(payload)
        assert loaded.get("ULCC").key == "ULCC"
        assert loaded.get("ulcc").key == "ULCC"

    @pytest.mark.parametrize("key", [123, True, ["ulcc"], "  "])
    def test_class_key_must_be_nonempty_string(self, raw_payload, key):
        bad = copy.deepcopy(raw_payload)
        bad["classes"][0]["key"] = key
        with pytest.raises(ValueError, match="key missing or duplicated"):
            parse_tanker_size_classes(bad)

    @pytest.mark.parametrize("query", ["ulcc-x", " ULCC-X ", "ULCC-X"])
    def test_padded_alias_is_found(self, raw_payload, query):
        payload = copy.deepcopy(raw_payload)
        payload["classes"][0]["aliases"] = [" ULCC-X "]
        assert parse_tanker_size_classes(payload).get(query).key == "ulcc"

    @pytest.mark.parametrize("name", ["kinds", "statuses"])
    @pytest.mark.parametrize("value", [["typo"], "bad", None])
    def test_metadata_declarations_match_constants(self, raw_payload, name, value):
        bad = copy.deepcopy(raw_payload)
        bad["meta"][name] = value
        with pytest.raises(ValueError, match=rf"meta.{name}.*must match"):
            parse_tanker_size_classes(bad)

    def test_metadata_declarations_are_optional(self, raw_payload):
        payload = copy.deepcopy(raw_payload)
        del payload["meta"]["kinds"]
        del payload["meta"]["statuses"]
        assert len(parse_tanker_size_classes(payload).classes) == len(EXPECTED_CLASSES)

    @pytest.mark.parametrize("key", ["lr1", "panamax"])
    def test_governing_text_uses_limit_reference(self, db, key):
        constraint = db.get(key).governing_constraint
        assert constraint["limit_ref"] == "panamax_locks"
        assert not any(character.isdigit() for character in constraint["text"])

    def test_missing_optional_schemes_rejects_unknown_lookup(self, raw_payload):
        payload = copy.deepcopy(raw_payload)
        del payload["meta"]["schemes"]
        for record in payload["classes"]:
            for quantities in CLASS_QUANTITY_FIELDS:
                for quantity in record.get(quantities, []):
                    quantity.pop("scheme", None)
        loaded = parse_tanker_size_classes(payload)
        with pytest.raises(ValueError, match="unknown scheme"):
            loaded.classes_for_dwt(100_000, scheme="afra")


def test_incompatible_deadweight_units(raw_payload):
    bad = copy.deepcopy(raw_payload)
    bad["meta"]["units"]["dwt_t"] = "kg"
    with pytest.raises(ValueError, match="dwt_t"):
        parse_tanker_size_classes(bad)


def test_text_cannot_authorize_assumptions(db):
    with pytest.raises(ValueError, match="include_assumed"):
        db.classes_for_dwt(100000, include_assumed="false")
