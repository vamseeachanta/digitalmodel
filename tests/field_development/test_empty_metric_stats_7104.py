# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""F2 of the architecture_patterns module report (#7104): a metric with no data.

``benchmarks._describe`` of an empty list returned count 0 with min, max and
mean 0.0, so a concept with no tree count read as "0 trees per project". A
metric with no data now has count 0 and min, max and mean None (not
established); a metric with data is unchanged.

Hand values: "b" has 6 trees and 1 manifold; "a" has 4 trees and no
manifold count. FPSO trees: count 2, min 4, max 6, mean 5.0; FPSO
manifolds: count 1, all 1. "c" (Subsea Tieback) has 2 trees and no manifold
count, so its manifold metric has no data.
"""
from digitalmodel.field_development.architecture_patterns import equipment_stats_by_concept
from digitalmodel.field_development.benchmarks import load_projects, subsea_architecture_stats

RECORDS = [
    {"name": "a", "concept_type": "FPSO", "water_depth_m": 1200.0, "num_trees": 4},
    {"name": "b", "concept_type": "FPSO", "water_depth_m": 1300.0, "num_trees": 6, "num_manifolds": 1},
    {"name": "c", "concept_type": "Subsea tieback", "water_depth_m": 500.0, "num_trees": 2},
]
EMPTY = {"count": 0, "min": None, "max": None, "mean": None}


def test_concept_with_no_manifold_count_is_not_zero_manifolds():
    stats = equipment_stats_by_concept(load_projects(RECORDS))
    assert stats["Subsea Tieback"]["manifolds_per_project"] == EMPTY
    assert stats["Subsea Tieback"]["trees_per_project"] == {"count": 1, "min": 2, "max": 2, "mean": 2.0}
    assert stats["FPSO"]["trees_per_project"] == {"count": 2, "min": 4, "max": 6, "mean": 5.0}
    assert stats["FPSO"]["manifolds_per_project"] == {"count": 1, "min": 1, "max": 1, "mean": 1.0}


def test_subsea_architecture_stats_with_no_data():
    stats = subsea_architecture_stats(load_projects(RECORDS))
    assert stats["tieback_distance"] == EMPTY
    assert subsea_architecture_stats([])["trees_per_project"] == EMPTY

