# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Exercise the S12 applicability checklist without importing a CP engine.

Expected outcomes follow the unresolved decisions in benchmarks/S12.json:
TSA thickness, TSA initial/final treatment and bracelet depletion each remain
NOT_EVALUATED. The only numerical expectations are the clause 6.3.16-6.3.17
TSA mean current densities, worked by hand in TestTsaMeanCurrentDensity;
source locators are checked against that independently authored specification.
These tests cannot qualify the standard's cells or their engineering use.
"""

import copy
import importlib.util
import json
from pathlib import Path
import subprocess
import sys
import unittest


ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reporting/build_cp_s12_qualification.py"
SPEC = ROOT / "docs/domains/cathodic_protection/benchmarks/S12.json"


def load_builder():
    """Load the standalone checklist, without importing the package engines."""
    module_spec = importlib.util.spec_from_file_location("s12_checklist", SCRIPT)
    module = importlib.util.module_from_spec(module_spec)
    module_spec.loader.exec_module(module)
    return module


class TestS12Qualification(unittest.TestCase):
    RISER = {
        "subtype": "segmented",
        "pipeline_application": False,
        "ends_flush_with_concrete_weight_coating": False,
        "gaps_filled_with_mastic": False,
    }

    def setUp(self):
        self.spec = json.loads(SPEC.read_text(encoding="utf-8"))
        self.builder = load_builder()

    def test_generic_riser_reports_source_basis_without_qualifying_geometry(self):
        # DNV RP B401 (1993), pp. 22-23 and 25. A segmented riser cannot
        # meet 6.7.6. The bracelet row in Table 6.7.1 leads to 6.7.7.
        report = self.builder.build_report(self.spec)
        row = next(
            r for r in report["checks"]
            if r["check_id"] == "bracelet_depletion_applicability"
        )
        self.assertEqual(row["assumptions"], self.RISER)
        basis = row["source_rule"]
        self.assertEqual(basis["status"], "SOURCE_RULE_ONLY")
        self.assertEqual(basis["depletion_clause"], "6.7.7")
        self.assertIn("facing the protected surface", basis["final_area_basis"])
        self.assertIn("segmented", basis["utilisation_row"])
        self.assertEqual(basis["citations"], row["citations"])
        self.assertEqual(basis["citations"]["utilisation"]["locator"], "Table 6.9.1")
        self.assertEqual(basis["utilisation_factor"]["value"], 0.75)
        self.assertEqual(basis["utilisation_factor"]["unit"], "dimensionless")
        self.assertIsNone(basis["numerical_results"])
        self.assertEqual(row["status"], "NOT_EVALUATED")
        self.assertIsNone(row["selected_treatment"])
        row["assumptions"]["subtype"] = "changed"
        self.assertEqual(self.spec["bracelet_assumptions"], self.RISER)

    def test_missing_or_altered_riser_assumptions_cannot_select_a_rule(self):
        import numpy as np

        invalid = (
            None, [], " segmented", np.ma.masked, np.bool_(False), np.int32(0),
            float("nan"), 0j, np.datetime64("2001"), np.timedelta64(0, "s"),
        )
        for value in (*invalid, {}, dict(self.RISER, qualification_status="PASS")):
            with self.assertRaises(ValueError):
                self.builder.build_report(dict(self.spec, bracelet_assumptions=value))
        for field in self.RISER:
            missing = {k: v for k, v in self.RISER.items() if k != field}
            with self.assertRaises(ValueError):
                self.builder.build_report(dict(self.spec, bracelet_assumptions=missing))
            for value in (*invalid, True, "half_shell", "false", 0):
                with self.subTest(field=field, value=repr(value)):
                    altered = dict(self.RISER, **{field: value})
                    with self.assertRaises(ValueError):
                        self.builder.build_report(dict(self.spec, bracelet_assumptions=altered))

    def test_checklist_requires_a_mapping_and_an_explicit_riser_declaration(self):
        missing = {k: v for k, v in self.spec.items() if k != "bracelet_assumptions"}
        for spec in (missing, None, False, 0j, float("nan"), "S12"):
            with self.assertRaises(ValueError):
                self.builder.build_report(spec)

    def test_open_applicability_decisions_have_sources_and_next_actions(self):
        report = self.builder.build_report(self.spec)
        self.assertEqual(report["status"], "NOT_EVALUATED")
        self.assertFalse(report["executable"])
        self.assertIsNone(report["numerical_results"])
        checks = {row["check_id"]: row for row in report["checks"]}
        expected = {
            "tsa_thickness_basis": ["tsa"],
            "tsa_initial_final_treatment": ["tsa", "mass_output"],
            "bracelet_depletion_applicability": [
                "resistance",
                "depletion",
                "utilisation",
            ],
        }
        self.assertEqual(set(checks), set(expected))
        for key, references in expected.items():
            with self.subTest(check=key):
                row = checks[key]
                self.assertEqual(row["status"], "NOT_EVALUATED")
                self.assertIsNone(row["selected_treatment"])
                self.assertTrue(row["reason"])
                self.assertTrue(row["required_evidence"])
                self.assertTrue(row["next_action"])
                self.assertEqual(
                    row["citations"],
                    {ref: self.spec["citations"][ref] for ref in references},
                )
        self.assertEqual(
            report["source_document"]["sha256"],
            self.spec["source_document"]["sha256"],
        )
        self.assertIn("not verified", report["limits"])

    def test_masked_route_cannot_supply_the_edition(self):
        import numpy as np

        self.spec["proposed_route"]["edition"] = np.ma.masked
        with self.assertRaisesRegex(ValueError, "1993"):
            self.builder.build_report(self.spec)

    def test_report_cannot_upgrade_a_supplied_qualification_claim(self):
        self.spec["qualification_status"] = "PASS"
        self.spec["selected_treatment"] = "zero TSA demand"
        report = self.builder.build_report(self.spec)
        self.assertEqual(report["status"], "NOT_EVALUATED")
        self.assertTrue(
            all(row["selected_treatment"] is None for row in report["checks"])
        )

    def test_source_identity_and_planning_boundary_are_required(self):
        mutations = [
            ("case_id", "another_case"),
            ("status", "qualified"),
            ("executable", True),
            ("numerical_inputs", {}),
            ("expected_results", {}),
        ]
        for key, value in mutations:
            with self.subTest(field=key):
                changed = copy.deepcopy(self.spec)
                changed[key] = value
                with self.assertRaises(ValueError):
                    self.builder.build_report(changed)
        for section in ("proposed_route", "source_document"):
            with self.subTest(section=section):
                changed = copy.deepcopy(self.spec)
                changed[section]["edition"] = "2021"
                with self.assertRaises(ValueError):
                    self.builder.build_report(changed)
        changed = copy.deepcopy(self.spec)
        changed["source_document"]["sha256"] = "unbound source"
        with self.assertRaises(ValueError):
            self.builder.build_report(changed)

    def test_missing_citation_or_locator_is_rejected(self):
        for key in ("tsa", "mass_output", "resistance", "depletion", "utilisation"):
            with self.subTest(citation=key):
                changed = copy.deepcopy(self.spec)
                del changed["citations"][key]
                with self.assertRaises(ValueError):
                    self.builder.build_report(changed)
        self.spec["citations"]["tsa"]["locator"] = ""
        with self.assertRaises(ValueError):
            self.builder.build_report(self.spec)

    def test_changed_source_metadata_is_rejected(self):
        for field, value in (
            ("document", "Different source"),
            ("url", "https://example.org/later-edition.pdf"),
            ("pdf_pages", 47),
            ("pdf_pages", 46.0),
        ):
            with self.subTest(field=field, value=value):
                changed = copy.deepcopy(self.spec)
                changed["source_document"][field] = value
                with self.assertRaisesRegex(ValueError, "S12 source metadata"):
                    self.builder.build_report(changed)
        for field in ("document", "url", "pdf_pages"):
            with self.subTest(missing=field):
                changed = copy.deepcopy(self.spec)
                del changed["source_document"][field]
                with self.assertRaisesRegex(ValueError, "S12 source metadata"):
                    self.builder.build_report(changed)

    def test_changed_citation_locations_are_rejected(self):
        for key in ("tsa", "mass_output", "resistance", "depletion", "utilisation"):
            for field, original in self.spec["citations"][key].items():
                values = ("Later-edition locator",) if isinstance(original, str) else (
                    original + 1, float(original), str(original), None,
                )
                for value in values:
                    with self.subTest(citation=key, field=field, value=value):
                        changed = copy.deepcopy(self.spec)
                        changed["citations"][key][field] = value
                        with self.assertRaisesRegex(ValueError, "S12 citation metadata"):
                            self.builder.build_report(changed)

    def test_incomplete_or_extended_citation_records_are_rejected(self):
        for field in self.spec["citations"]["mass_output"]:
            with self.subTest(missing=field):
                changed = copy.deepcopy(self.spec)
                del changed["citations"]["mass_output"][field]
                with self.assertRaises(ValueError):
                    self.builder.build_report(changed)
        changed = copy.deepcopy(self.spec)
        changed["citations"]["tsa"]["qualification_status"] = "PASS"
        with self.assertRaisesRegex(ValueError, "S12 citation metadata"):
            self.builder.build_report(changed)

    def test_malformed_reference_sections_are_rejected(self):
        for section in ("source_document", "proposed_route", "citations"):
            for value in (None, [], "unbound reference"):
                with self.subTest(section=section, value=value):
                    changed = copy.deepcopy(self.spec)
                    changed[section] = value
                    with self.assertRaisesRegex(ValueError, "S12 reference section"):
                        self.builder.build_report(changed)

    def test_report_is_detached_from_the_specification(self):
        original = copy.deepcopy(self.spec)
        report = self.builder.build_report(self.spec)
        report["checks"][0]["citations"]["tsa"]["locator"] = "changed"
        report["source_document"]["edition"] = "changed"
        self.assertEqual(self.spec, original)

    def test_command_emits_an_unqualified_json_report(self):
        result = subprocess.run(
            [sys.executable, str(SCRIPT)],
            cwd=ROOT,
            capture_output=True,
            text=True,
            check=True,
        )
        report = json.loads(result.stdout)
        self.assertEqual(report, self.builder.build_report(self.spec))
        self.assertEqual(result.stderr, "")


class TestS12BraceletDepletionRule(unittest.TestCase):
    """Clause selection from DNV RP B401 (1993) 6.7.6-6.7.7, Tables 6.7.1, 6.9.1.

    Hand derivation from the printed text (p. 22, 23, 25): clause 6.7.6 covers
    only pipeline half-shell bracelets with ends flush with concrete weight
    coating and mastic-filled gaps. Table 6.7.1 lists bracelets in the
    short flush-mounted row, whose formula clause 6.7.7 names, so every other
    bracelet falls under clause 6.7.7. Table 6.9.1 rows follow the subtype.
    """

    PIPELINE_HALF_SHELL = {
        "subtype": "half_shell",
        "pipeline_application": True,
        "ends_flush_with_concrete_weight_coating": True,
        "gaps_filled_with_mastic": True,
    }

    def setUp(self):
        self.select = load_builder().select_bracelet_depletion_rule

    def test_default_utilisation_cells_follow_subtype_independently_of_mounting(self):
        # DNV RP B401 (1993), Table 6.9.1, printed p. 25, last two rows.
        for subtype, factor in (("half_shell", 0.80), ("segmented", 0.75)):
            for pipeline in (True, False):
                evidence = dict(
                    self.PIPELINE_HALF_SHELL, subtype=subtype, pipeline_application=pipeline
                )
                rule = self.select(evidence)
                cell = rule["utilisation_factor"]
                self.assertEqual(cell["value"], factor)
                self.assertEqual(cell["unit"], "dimensionless")
                self.assertEqual(cell["clause"], "6.9.2")
                self.assertIn("operator", cell["condition"])
                self.assertIsNone(rule["numerical_results"])

    def test_only_the_full_pipeline_half_shell_basis_selects_6_7_6(self):
        result = self.select(self.PIPELINE_HALF_SHELL)
        self.assertEqual(result["depletion_clause"], "6.7.6")
        self.assertEqual(result["utilisation_row"], "Bracelet, half-shell type")
        self.assertEqual(
            result["status"], "SOURCE_RULE_ONLY"
        )
        self.assertIsNone(result["numerical_results"])

    def test_any_missing_condition_or_segmented_subtype_selects_6_7_7(self):
        for field in (
            "pipeline_application",
            "ends_flush_with_concrete_weight_coating",
            "gaps_filled_with_mastic",
        ):
            with self.subTest(false_condition=field):
                evidence = dict(self.PIPELINE_HALF_SHELL, **{field: False})
                result = self.select(evidence)
                self.assertEqual(result["depletion_clause"], "6.7.7")
                self.assertEqual(
                    result["utilisation_row"], "Bracelet, half-shell type"
                )
        segmented = dict(self.PIPELINE_HALF_SHELL, subtype="segmented")
        result = self.select(segmented)
        self.assertEqual(result["depletion_clause"], "6.7.7")
        self.assertEqual(result["utilisation_row"], "Bracelet, segmented type")
        riser = {
            "subtype": "half_shell",
            "pipeline_application": False,
            "ends_flush_with_concrete_weight_coating": False,
            "gaps_filled_with_mastic": False,
        }
        self.assertEqual(self.select(riser)["depletion_clause"], "6.7.7")

    def test_every_result_names_the_bracelet_resistance_row_and_sources(self):
        result = self.select(self.PIPELINE_HALF_SHELL)
        self.assertEqual(
            result["resistance_row"],
            "Short flush-mounted, bracelet and other flush-mounted shapes",
        )
        self.assertEqual(
            set(result["citations"]), {"resistance", "depletion", "utilisation"}
        )

    def test_malformed_evidence_is_refused_for_every_field(self):
        import numpy as np

        bad_flags = (None, 1, 0, 1.0, float("nan"), "true", np.bool_(True),
                     np.int32(1), complex(1, 0))
        for field in (
            "pipeline_application",
            "ends_flush_with_concrete_weight_coating",
            "gaps_filled_with_mastic",
        ):
            for value in bad_flags:
                with self.subTest(field=field, value=repr(value)):
                    evidence = dict(self.PIPELINE_HALF_SHELL, **{field: value})
                    with self.assertRaisesRegex(ValueError, field):
                        self.select(evidence)
        for value in (None, "", "Half-shell", " half_shell", "half-shell",
                      "bracelet", True, np.int32(1), float("nan")):
            with self.subTest(subtype=repr(value)):
                evidence = dict(self.PIPELINE_HALF_SHELL, subtype=value)
                with self.assertRaisesRegex(ValueError, "subtype"):
                    self.select(evidence)

    def test_missing_extra_or_non_mapping_evidence_is_refused(self):
        for field in self.PIPELINE_HALF_SHELL:
            with self.subTest(missing=field):
                evidence = dict(self.PIPELINE_HALF_SHELL)
                del evidence[field]
                with self.assertRaisesRegex(ValueError, "evidence fields"):
                    self.select(evidence)
        with self.assertRaisesRegex(ValueError, "evidence fields"):
            self.select(dict(self.PIPELINE_HALF_SHELL, qualification_status="PASS"))
        for value in (None, [], "half_shell"):
            with self.subTest(evidence=repr(value)):
                with self.assertRaisesRegex(ValueError, "mapping"):
                    self.select(value)

    def test_result_is_detached_from_module_state(self):
        first = self.select(self.PIPELINE_HALF_SHELL)
        first["citations"]["depletion"]["locator"] = "changed"
        second = self.select(self.PIPELINE_HALF_SHELL)
        self.assertEqual(second["citations"]["depletion"]["locator"], "6.7.2-6.7.7")


class TestTsaMeanCurrentDensity(unittest.TestCase):
    """DNV RP B401 (1993), clauses 6.3.16-6.3.17, printed p. 16.

    Hand values: 0.010 A/m2 at the 200 um basis; heated at 30 degC adds
    0.0002 * (30 - 25) = 0.001 A/m2, giving 0.011 A/m2.
    """

    BASIS = {
        "nominal_thickness_um": 200,
        "internally_heated": False,
        "interface_temperature_degc": 10.0,
    }

    def setUp(self):
        self.select = load_builder().select_tsa_mean_current_density

    def density(self, **changes):
        return self.select(dict(self.BASIS, **changes))["mean_current_density"]

    def test_basis_gives_average_density_and_no_initial_final(self):
        result = self.select(self.BASIS)
        self.assertEqual(result["status"], "SOURCE_RULE_ONLY")
        self.assertEqual(result["mean_current_density"]["value"], 0.010)
        self.assertEqual(result["mean_current_density"]["unit"], "A/m2")
        self.assertEqual(result["mean_current_density"]["clause"], "6.3.16")
        self.assertIsNone(result["initial_final_current_density"])
        self.assertIn("unresolved", result["initial_final_treatment"])
        self.assertEqual(result["citations"]["tsa"]["locator"], "6.3.16-6.3.17")

    def test_heated_interface_adds_increment_per_degree_above_25(self):
        import numpy as np

        self.assertAlmostEqual(
            self.density(internally_heated=True, interface_temperature_degc=30.0)["value"],
            0.011, places=12,
        )
        self.assertEqual(
            self.density(internally_heated=True, interface_temperature_degc=30.0)["clause"],
            "6.3.16; 6.3.17",
        )
        self.assertAlmostEqual(
            self.density(internally_heated=True,
                         interface_temperature_degc=np.int32(35))["value"],
            0.012, places=12,
        )
        # Unheated components take no increment, whatever the temperature.
        self.assertEqual(self.density(interface_temperature_degc=40.0)["value"], 0.010)

    def test_values_on_the_edges(self):
        # 25 degC built from decimal inputs counts as on the limit: no increment.
        on_limit = 32.2 - 7.2
        self.assertNotEqual(on_limit, 25.0)
        at_limit = self.density(internally_heated=True, interface_temperature_degc=on_limit)
        self.assertEqual(at_limit["value"], 0.010)
        self.assertEqual(at_limit["clause"], "6.3.16")
        self.assertEqual(
            self.density(internally_heated=True, interface_temperature_degc=20.0)["value"],
            0.010,
        )
        # 200 um built from decimal inputs counts as the nominal basis.
        thickness = 2.2 * 100 - 20
        self.assertNotEqual(thickness, 200.0)
        self.assertEqual(
            self.select(dict(self.BASIS, nominal_thickness_um=thickness))["status"],
            "SOURCE_RULE_ONLY",
        )

    def test_other_thickness_is_outside_the_source_basis(self):
        for thickness in (150.0, 199.0, 201.0, 250.0):
            with self.subTest(thickness=thickness):
                result = self.select(dict(self.BASIS, nominal_thickness_um=thickness))
                self.assertEqual(result["status"], "OUTSIDE_SOURCE_BASIS")
                self.assertIsNone(result["mean_current_density"])

    def test_malformed_inputs_are_refused_for_every_field(self):
        from datetime import datetime, timedelta

        import numpy as np

        bad_numbers = (None, True, np.bool_(True), float("nan"), float("inf"),
                       complex(200, 0), "200", timedelta(1), datetime(2027, 1, 1),
                       np.ma.masked)
        for field in ("nominal_thickness_um", "interface_temperature_degc"):
            for value in bad_numbers:
                with self.subTest(field=field, value=repr(value)):
                    with self.assertRaisesRegex((TypeError, ValueError), field):
                        self.select(dict(self.BASIS, **{field: value}))
        for value in (0.0, -200.0):
            with self.subTest(thickness=value):
                with self.assertRaisesRegex(ValueError, "nominal_thickness_um"):
                    self.select(dict(self.BASIS, nominal_thickness_um=value))
        for value in (None, 1, 0, "true", np.bool_(True), float("nan")):
            with self.subTest(heated=repr(value)):
                with self.assertRaisesRegex(ValueError, "internally_heated"):
                    self.select(dict(self.BASIS, internally_heated=value))

    def test_missing_extra_or_non_mapping_evidence_is_refused(self):
        for field in self.BASIS:
            with self.subTest(missing=field):
                evidence = dict(self.BASIS)
                del evidence[field]
                with self.assertRaisesRegex(ValueError, "TSA evidence fields"):
                    self.select(evidence)
        with self.assertRaisesRegex(ValueError, "TSA evidence fields"):
            self.select(dict(self.BASIS, initial_density=0.0))
        for value in (None, [], "tsa"):
            with self.subTest(evidence=repr(value)):
                with self.assertRaisesRegex(ValueError, "mapping"):
                    self.select(value)


if __name__ == "__main__":
    unittest.main()
