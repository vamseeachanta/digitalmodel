# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Economics screens from caller-supplied, cited inputs (#8068 routing).

Submodules, imported by name (this package imports none of them eagerly):

* ``energy_tech_screen``: levelised cost of energy for a generation technology.
* ``ppa_vs_grid_screen``: power purchase agreement against grid supply.
* ``lng_export_economics``: LNG operating cost, cargo value, shipping and payback.
* ``lng_terminal_cost``: LNG export terminal capital cost from public projects.
* ``pipeline_cost_model``: caller-priced subset of pipeline capital cost.

No price, tariff or emission data is built in; every value comes from the caller.
"""
