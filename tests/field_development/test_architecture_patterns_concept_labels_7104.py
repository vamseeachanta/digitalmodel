# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""F1 of the architecture_patterns module report (#7104): concept labels.

``benchmarks.concept_probability_matrix`` merges spellings of one concept
("FPSO", "fpso", "Subsea tieback") through ``_concept_label``;
``layout_distribution`` and ``equipment_stats_by_concept`` grouped the raw
text, so one concept was split across rows.
"""
from digitalmodel.field_development.architecture_patterns import (
    equipment_stats_by_concept,
    layout_distribution,
)
from digitalmodel.field_development.benchmarks import concept_probability_matrix, load_projects

RECORDS = [
    {"name": "a", "concept_type": "FPSO", "layout_type": "cluster", "water_depth_m": 1200.0, "num_trees": 4},
    {"name": "b", "concept_type": "fpso", "layout_type": "cluster", "water_depth_m": 1300.0, "num_trees": 6,
     "num_manifolds": 1},
    {"name": "c", "concept_type": "Subsea tieback", "layout_type": "daisy chain", "water_depth_m": 500.0,
     "num_trees": 2},
    {"name": "d", "concept_type": " ", "layout_type": "cluster", "num_trees": 9},
]


def test_layout_distribution_merges_concept_spellings():
    projects = load_projects(RECORDS)
    assert layout_distribution(projects) == {"FPSO": {"cluster": 2}, "Subsea Tieback": {"daisy chain": 1}}
    assert set(concept_probability_matrix(projects)["800-1500m"]) == {"FPSO"}


def test_equipment_stats_merge_concept_spellings():
    stats = equipment_stats_by_concept(load_projects(RECORDS))
    assert sorted(stats) == ["FPSO", "Subsea Tieback"]
    assert stats["FPSO"]["trees_per_project"] == {"count": 2, "min": 4, "max": 6, "mean": 5.0}
    assert stats["FPSO"]["manifolds_per_project"]["count"] == 1
