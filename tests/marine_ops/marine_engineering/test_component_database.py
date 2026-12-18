"""Regression tests for the historical property helpers and the production CSV loader."""

import hashlib
import json
from dataclasses import asdict
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_engineering.mooring_analysis.component_database import (
    ChainGrade,
    ChainProperties,
    ComponentDatabase,
    LinkType,
    WireRopeProperties,
)


class TestChainProperties:
    """Test chain property calculations from Excel formulas."""

    def test_excel_mbl_formula_76mm_r4_stud_link(self):
        """Check the historical 76 mm R4 stud-link MBL formula in kN."""
        chain = ChainProperties.from_excel_formula(
            diameter=76,
            grade=ChainGrade.R4,
            link_type=LinkType.STUD_LINK
        )

        # Phase 1 final validation report, "Component Database": historical R4
        # stud-link fit, with diameter in mm and the result in kN.
        expected_mbl = 21.9 * 76**2 / 1000 * 1.12
        assert chain.mbl == pytest.approx(expected_mbl, rel=0.01)

    def test_excel_stiffness_formula_stud_link(self):
        """Check the stud-link branch of the historical Sheet 15 formula."""
        chain = ChainProperties.from_excel_formula(76, ChainGrade.R4, LinkType.STUD_LINK)

        # marine_excel_analysis_report.md §3.2.3 transcribes Sheet 15's
        # stud-link axial rigidity in N. The component schema reports EA in kN.
        sheet_ea_n = 64_000_000_000
        assert chain.stiffness == sheet_ea_n / 1000

    def test_grade_factors(self):
        """Validate grade factors: R3=1.0, R4=1.12, R5=1.25."""
        diameter = 50

        chain_r3 = ChainProperties.from_excel_formula(
            diameter, ChainGrade.R3, LinkType.STUD_LINK
        )
        chain_r4 = ChainProperties.from_excel_formula(
            diameter, ChainGrade.R4, LinkType.STUD_LINK
        )
        chain_r5 = ChainProperties.from_excel_formula(
            diameter, ChainGrade.R5, LinkType.STUD_LINK
        )

        # Phase 1 final validation report, grade factors at fixed diameter.
        # R4 should be 1.12× R3
        ratio_r4_r3 = chain_r4.mbl / chain_r3.mbl
        assert ratio_r4_r3 == pytest.approx(1.12, rel=1e-6), (
            f"R4/R3 ratio {ratio_r4_r3:.3f} != expected 1.12"
        )

        # R5 should be 1.25× R3
        ratio_r5_r3 = chain_r5.mbl / chain_r3.mbl
        assert ratio_r5_r3 == pytest.approx(1.25, rel=1e-6), (
            f"R5/R3 ratio {ratio_r5_r3:.3f} != expected 1.25"
        )

    def test_studless_vs_stud_link_mbl(self):
        """Validate studless has lower MBL than stud link."""
        diameter = 50

        stud = ChainProperties.from_excel_formula(
            diameter, ChainGrade.R3, LinkType.STUD_LINK
        )
        studless = ChainProperties.from_excel_formula(
            diameter, ChainGrade.R3, LinkType.STUDLESS
        )

        # Sheet 15 fits in marine_excel_analysis_report.md §3.2.3 share
        # the same diameter term, leaving the ratio of their coefficients.
        ratio = studless.mbl / stud.mbl
        expected_ratio = 19900 / 21900

        assert ratio == pytest.approx(expected_ratio, rel=1e-6), (
            f"Studless/Stud ratio {ratio:.3f} != expected {expected_ratio:.3f}"
        )

    def test_weight_calculations(self):
        """Validate weight in air and water calculations."""
        chain = ChainProperties.from_excel_formula(
            diameter=76,
            grade=ChainGrade.R4,
            link_type=LinkType.STUD_LINK
        )

        # Weight in water should be less than weight in air (buoyancy)
        assert chain.weight_water < chain.weight_air, (
            "Submerged weight should be less than air weight"
        )

        # Buoyancy factor = (1 - ρ_water/ρ_steel) = (1 - 1025/7850)
        buoyancy_factor = 1 - 1025/7850
        expected_weight_water = chain.weight_air * buoyancy_factor

        assert chain.weight_water == pytest.approx(expected_weight_water, rel=1e-6)

    def test_weight_force_property(self):
        """Validate weight_force_water property calculation."""
        chain = ChainProperties.from_excel_formula(
            diameter=76,
            grade=ChainGrade.R4,
            link_type=LinkType.STUD_LINK
        )

        # Force = mass * g, with g from marine_excel_analysis_report.md §4.1.
        expected_force = chain.weight_water * 9.8065

        assert chain.weight_force_water == pytest.approx(expected_force, rel=1e-6)

    @pytest.mark.parametrize("diameter", [-120.0, 0.0, float("nan"), float("inf")])
    def test_rejects_nonpositive_or_nonfinite_diameter(self, diameter):
        """The squared-diameter fits must not turn -120 mm into a 120 mm chain (#4349)."""
        with pytest.raises(ValueError, match="diameter"):
            ChainProperties.from_excel_formula(diameter, ChainGrade.R4, LinkType.STUDLESS)


class TestWireRopeProperties:
    """Test wire rope property calculations."""

    def test_6x36_iwrc_mbl_formula(self):
        """Validate 6×36 IWRC MBL formula."""
        diameter = 40
        wire = WireRopeProperties.from_excel_formula(
            diameter, construction="6x36 IWRC"
        )

        # At fixed construction and grade the historical MBL law is quadratic
        # in diameter. Its construction coefficient cancels in the size ratio.
        small = WireRopeProperties.from_excel_formula(20, construction="6x36 IWRC")
        assert small.mbl > 0
        assert wire.mbl / small.mbl == pytest.approx((diameter / 20) ** 2, rel=1e-6)

    def test_construction_mbl_differences(self):
        """Validate different constructions have different MBL factors."""
        diameter = 40

        wire_6x36 = WireRopeProperties.from_excel_formula(diameter, "6x36 IWRC")
        wire_6x19 = WireRopeProperties.from_excel_formula(diameter, "6x19 Seale")
        wire_8x19 = WireRopeProperties.from_excel_formula(diameter, "8x19 Warrington")

        # Historical ordering at a common diameter and grade: the 6x36 fit
        # gives a higher MBL than each of the other two construction fits.
        assert wire_6x36.mbl > wire_6x19.mbl
        assert wire_6x36.mbl > wire_8x19.mbl

    @pytest.mark.xfail(
        strict=True, raises=AssertionError,
        reason="The historical wire helper returns constant EA for every diameter of a construction.",
    )
    def test_effective_modulus(self):
        """Check axial rigidity for geometrically similar wires of the same grade."""
        small = WireRopeProperties.from_excel_formula(20, "6x36 IWRC")
        large = WireRopeProperties.from_excel_formula(40, "6x36 IWRC")

        # EA = E_eff * A. Fixed construction and grade give the same modulus
        # and fill factor, so EA scales with nominal diameter squared.
        assert large.stiffness / small.stiffness == pytest.approx((40 / 20) ** 2)


class TestComponentDatabase:
    """Test component database loading and queries."""

    def test_database_loading(self):
        database = ComponentDatabase()

        # Public seed README, coverage table: chain has no qualified rows.
        # Each wire/line family has one row for every sampled family diameter.
        excerpt = json.loads(
            (database.data_dir / "sources" / "moorpy_coefficients.json").read_text()
        )
        assert database.chain_db.empty
        assert len(database.wire_db) == len(excerpt["wire"]) * len(excerpt["wire_diameters_mm"])
        assert len(database.line_db) == len(excerpt["line"]) * len(excerpt["line_diameters_mm"])

    def test_get_chain_by_specification(self, synthetic_chain_database):
        database, oracle, _ = synthetic_chain_database
        # Look up an authored row by its three identity fields and recover its properties.
        row = oracle["rows"][0]
        chain = database.get_chain(row["diameter"], row["grade"], row["link_type"])
        assert asdict(chain) == row

    def test_get_chain_not_found(self, synthetic_chain_database):
        database, oracle, _ = synthetic_chain_database
        # The fixture specifies absent diameter, grade and link-type combinations.
        for specification in oracle["missing_specifications"]:
            with pytest.raises(ValueError, match="Chain not found"):
                database.get_chain(**specification)

    def test_find_chain_by_mbl(self, synthetic_chain_database):
        database, _, _ = synthetic_chain_database
        chain = database.find_chain_by_mbl(100, grade="R4", safety_factor=1.0)
        # At 100 kN, the smallest qualifying authored R4 stud link is 20 mm.
        assert chain.part_number == "small-stud"

    def test_find_chain_with_safety_factor(self, synthetic_chain_database):
        database, _, _ = synthetic_chain_database
        chain = database.find_chain_by_mbl(100, grade="R4", safety_factor=1.5)
        # The synthetic 79 mm row meets the 150 kN threshold exactly.
        assert chain.part_number == "medium-stud"
        assert chain.grade == "R4"
        assert chain.diameter == 79
        assert chain.mbl == 150

    def test_database_performance(self, synthetic_chain_database):
        import time

        database, oracle, _ = synthetic_chain_database
        row = oracle["rows"][0]
        start = time.perf_counter()
        database.get_chain(row["diameter"], row["grade"], row["link_type"])
        duration = (time.perf_counter() - start) * 1000

        # Existing 10 ms single-lookup budget excludes fixture and loader setup.
        assert duration < 10, f"Query took {duration:.3f}ms (requirement: <10ms)"


class TestComponentDatabaseIntegration:
    """Integration tests with multiple components."""

    # Match the legacy fixture diameters across the three historical grades.
    diameters = (16, 19, 20, 22, 24, 28, 32, 34, 36, 38, 40, 44, 46, 48, 50,
                 52, 56, 58, 60, 62, 64, 66, 76, 78, 79, 81)

    def test_all_chains_have_positive_properties(self):
        # Submerged steel chain has positive linear mass, breaking load and rigidity.
        for diameter in self.diameters:
            for grade in (ChainGrade.R3, ChainGrade.R4, ChainGrade.R5):
                chain = ChainProperties.from_excel_formula(diameter, grade, LinkType.STUD_LINK)
                assert chain.mbl > 0
                assert chain.stiffness > 0
                assert chain.weight_air > 0
                assert chain.weight_water > 0

    def test_mbl_increases_with_diameter(self):
        # The R4 stud-link fit is proportional to D² across these increasing diameters.
        mbls = [
            ChainProperties.from_excel_formula(diameter, ChainGrade.R4, LinkType.STUD_LINK).mbl
            for diameter in self.diameters
        ]
        assert np.all(np.diff(mbls) > 0)

    def test_weight_scales_with_diameter_squared(self):
        """Validate weight scales approximately with diameter squared."""
        chain_small = ChainProperties.from_excel_formula(20, ChainGrade.R3, LinkType.STUD_LINK)
        chain_large = ChainProperties.from_excel_formula(40, ChainGrade.R3, LinkType.STUD_LINK)

        # Weight should scale with D^2 (cross-sectional area)
        # Ratio of weights ≈ (40/20)^2 = 4
        weight_ratio = chain_large.weight_air / chain_small.weight_air
        diameter_ratio_squared = (40/20) ** 2

        assert abs(weight_ratio - diameter_ratio_squared) / diameter_ratio_squared < 0.1, (
            f"Weight ratio {weight_ratio:.2f} deviates from D^2 scaling {diameter_ratio_squared:.2f}"
        )


# ============================================================================
# PRODUCTION CSV QUERIES WITH AN INDEPENDENT SYNTHETIC ORACLE
# ============================================================================

@pytest.fixture
def synthetic_chain_database(request, tmp_path):
    """Write independently authored rows and a matching synthetic sidecar.

    Numeric properties, units and hand-evaluated query outcomes are cited to
    synthetic_chain_round_trip.json. No historical formula helper or public
    component generator is used. Source metadata below is deliberately
    synthetic, including its schema-required revision and timestamp fields;
    it asserts no external retrieval or engineering qualification.
    """
    fixture_path = Path(__file__).with_name("synthetic_chain_round_trip.json")
    fixture_bytes = fixture_path.read_bytes()
    oracle = json.loads(fixture_bytes)
    rows = oracle["rows"]
    order = getattr(request, "param", "authored")
    if order == "reversed":
        rows = list(reversed(rows))
    elif order == "interleaved":
        rows = rows[::2] + rows[1::2]

    # The production provenance schema requires all three CSVs and an excerpt.
    tables = {
        "chain": pd.DataFrame(rows),
        "wire": pd.DataFrame(columns=[
            "diameter", "construction", "grade", "mbl", "stiffness",
            "weight_air", "weight_water",
        ]),
        "line": pd.DataFrame(columns=[
            "diameter", "material", "mbl", "stiffness", "weight_air", "weight_water",
        ]),
    }
    for kind, table in tables.items():
        table.to_csv(tmp_path / f"{kind}_properties.csv", index=False)
    (tmp_path / "sources").mkdir()
    (tmp_path / "sources" / "moorpy_coefficients.json").write_bytes(fixture_bytes)
    digest = hashlib.sha256(fixture_bytes).hexdigest()
    source = {
        "source_id": "synthetic-chain-round-trip",
        "name": "Independent synthetic chain fixture; test use only",
        "url": "https://example.invalid/synthetic-chain-round-trip",
        "commit": "0" * 40,
        "file": fixture_path.name,
        "locator": "rows identified by part_number",
        "retrieved_at": "2026-10-15T00:00:00Z",
        "license": "Synthetic test data only",
        "terms": "Authored for regression tests; no engineering use",
        "terms_url": "https://example.invalid/synthetic-test-terms",
        "sha256": digest,
    }
    records = [
        {
            "identity": {key: row[key] for key in ("diameter", "grade", "link_type")},
            "source": source["source_id"],
            "kind": "reference-model",
            "fixture_record": row["part_number"],
            "limitations": oracle["basis"],
        }
        for row in rows
    ]
    manifest = {
        "schema_version": 1,  # mooring_component_schema.validate_provenance
        "units": oracle["units"],
        "sources": {source["source_id"]: source},
        "diameter_source": {**source, "owner_repo": "repository test fixture"},
        "excerpt_sha256": digest,
        "tables": {
            kind: {
                "row_count": len(table),
                "sha256": hashlib.sha256(
                    (tmp_path / f"{kind}_properties.csv").read_bytes()
                ).hexdigest(),
            }
            for kind, table in tables.items()
        },
        "rows": {"chain": records, "wire": [], "line": []},
    }
    (tmp_path / "provenance.json").write_text(json.dumps(manifest))
    database = ComponentDatabase(tmp_path)
    return database, oracle, manifest


@pytest.mark.parametrize("synthetic_chain_database", ["authored", "reversed", "interleaved"], indirect=True)
class TestProductionChainRoundTrip:
    """Check listing, exact lookup and MBL selection against authored rows."""

    def test_listing_lookup_and_mbl_selection(self, synthetic_chain_database):
        database, oracle, manifest = synthetic_chain_database
        expected_rows = {row["part_number"]: row for row in oracle["rows"]}
        listed = database.list_available_chains().to_dict("records")
        assert {row["part_number"]: row for row in listed} == expected_rows
        assert len(listed) == len(expected_rows)

        # Listing and exact lookup preserve every property in the declared units.
        assert database.provenance["units"] == oracle["units"]
        for row in listed:
            specification = {
                key: row[key] for key in ("diameter", "grade", "link_type")
            }
            chain = database.get_chain(**specification)
            assert asdict(chain) == expected_rows[row["part_number"]]
            record = next(
                record for record in manifest["rows"]["chain"]
                if record["fixture_record"] == chain.part_number
            )
            expected_provenance = {
                **record,
                "source": manifest["sources"][record["source"]],
                "diameter_source": manifest["diameter_source"],
            }
            assert database.get_provenance("chain", **specification) == expected_provenance

        for case in oracle["selection_cases"]:
            available = database.list_available_chains(grade="R4", link_type="Stud Link")
            eligible = available[available["mbl"] >= case["target_mbl"]]
            assert set(eligible["part_number"]) == set(case["eligible"])
            if case["selected"] is None:
                with pytest.raises(ValueError, match="No R4 Stud Link chain found"):
                    database.find_chain_by_mbl(
                        case["required_mbl"], grade="R4", link_type="Stud Link",
                        safety_factor=case["safety_factor"],
                    )
            else:
                selected = database.find_chain_by_mbl(
                    case["required_mbl"], grade="R4", link_type="Stud Link",
                    safety_factor=case["safety_factor"],
                )
                assert asdict(selected) == expected_rows[case["selected"]]
                assert selected == database.get_chain(
                    selected.diameter, selected.grade, selected.link_type
                )
                assert database.get_provenance(
                    "chain", selected.diameter, grade=selected.grade,
                    link_type=selected.link_type,
                )["fixture_record"] == case["selected"]
        assert database.provenance == manifest

    def test_no_matching_specification(self, synthetic_chain_database):
        database, oracle, manifest = synthetic_chain_database
        for specification in oracle["missing_specifications"]:
            with pytest.raises(ValueError, match="Chain not found"):
                database.get_chain(**specification)
            with pytest.raises(ValueError, match="Provenance not found"):
                database.get_provenance("chain", **specification)
        # The missing grade is taken from the independent no-match oracle.
        missing_grade = next(
            specification["grade"] for specification in oracle["missing_specifications"]
            if specification["grade"] not in {row["grade"] for row in oracle["rows"]}
        )
        assert database.list_available_chains(grade=missing_grade).empty
        assert database.provenance == manifest


if __name__ == "__main__":
    # Run tests with verbose output
    pytest.main([__file__, "-v", "--tb=short"])
