# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""digitalmodel.economics: cost and energy-price screens from caller-supplied or cited inputs.

Modules (import each directly; this package imports nothing on load):

- energy_tech_screen:   levelised cost of energy for one generation technology (#8068)
- ppa_vs_grid_screen:   power purchase agreement against grid supply (#8068)
- interconnection_queue_screen: nearby queue entries, study duration, withdrawal share (#8068)
- lng_terminal_cost:    reference-class capital cost of an LNG export terminal
- lng_export_economics: LNG operating cost, cargo value, shipping and payback
- pipeline_cost_model:  pipeline cost model

Tests live in ``tests/field_development/``.
"""
