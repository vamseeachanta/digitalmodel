"""#5703: the material model cites the DNV-OS-E302 tables that hold chain values.

DNV-OS-E302 (October 2008, amended October 2009): Table B1 is the reference
list; the chain values are in Ch.2 Sec.2 Tables C1, C3 and E1 (clause
locators as recorded on #5703; no values from the standard are used here).
"""

from digitalmodel.orcaflex.mooring_design import MooringMaterialProperties


def test_material_properties_cite_e302_value_tables():
    doc = MooringMaterialProperties.__doc__
    assert "Table B1" not in doc
    assert "Tables C1, C3 and E1" in doc
    assert "October 2008" in doc
