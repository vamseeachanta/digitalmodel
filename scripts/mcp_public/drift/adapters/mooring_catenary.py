from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer
from digitalmodel.subsea.mooring_analysis.models import MooringLineProperties, LineType

UNITS = {
    "horizontal_tension": "_kn",
    "fairlead_tension": "_kn",
    "touchdown_tension": "_kn",
    "arc_length": "_m",
    "horizontal_distance": "_m",
    "fairlead_angle": "_deg",
    "catenary_parameter": "_m",
    "grounded_length": "_m",
    "vertical_height": "_m",
}


def run(a):
    line = MooringLineProperties(
        line_type=list(LineType)[0],
        length=a["length"],
        diameter=1.0,
        mbl=1.0,
        weight_water=a["weight"],
        ea=1.0,
    )
    r = CatenaryAnalyzer(water_depth=a["height"]).solve_catenary(
        line, a["H"], a["height"]
    )
    return {k + UNITS[k]: float(getattr(r, k)) for k in UNITS}
