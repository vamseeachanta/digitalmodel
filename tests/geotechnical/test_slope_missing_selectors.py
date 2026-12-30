"""Non-text spreadsheet cells cannot select lookup rules."""
import math

import pytest

from digitalmodel.geotechnical import slope_input_labels as labels


@pytest.mark.parametrize("lookup, args", [
    (labels.distributed_load_guidance, (labels.WaterLoadInput(math.nan),)),
    (labels.polygon_material_name, (labels.PolygonLabelInput(1, math.nan),
                                    (labels.MaterialLabel(1, "Clay"),))),
    (labels.reinforcement_properties, (labels.ReinforcementInput(math.nan),
                                       (labels.ReinforcementRule("Tie", "X", "Y"),))),
])
def test_nontext_selector(lookup, args):
    with pytest.raises(ValueError, match="text"):
        lookup(*args)
