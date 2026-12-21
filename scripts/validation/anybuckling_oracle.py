"""Standalone prescriptive plate calculation for the separate oracle environment."""

import json
import sys
from importlib.metadata import version
from importlib.util import find_spec


def main() -> None:
    isolated = sys.flags.isolated and sys.prefix != sys.base_prefix
    if not isolated or find_spec("digitalmodel"):
        sys.exit("run with -I in a dedicated oracle virtual environment")
    release = version("ANYbuckling")
    if (release, version("numpy"), version("scipy")) != ("0.1.3", "1.26.4", "1.13.1"):
        sys.exit("expected the versions in requirements-anybuckling-oracle.txt")
    from anybuckling import FlatStru

    p = json.load(sys.stdin)
    plate = FlatStru("Flat plate, unstiffened")
    plate.set_material(
        mat_yield=p["yield_mpa"],
        emodule=p["youngs_modulus_mpa"],
        material_factor=p["material_factor"],
        poisson=p["poisson"],
    )
    plate.set_plate_geometry(
        spacing=p["width_mm"], thickness=p["thickness_mm"], span=p["span_mm"]
    )
    plate.set_stresses(
        sigma_x1=p["sigma_x1_mpa"],
        sigma_x2=p["sigma_x2_mpa"],
        sigma_y1=p["sigma_y1_mpa"],
        sigma_y2=p["sigma_y2_mpa"],
        tau_xy=p["tau_xy_mpa"],
        pressure=p["pressure_mpa"],
    )
    plate.set_buckling_parameters(
        calculation_method="DNV-RP-C201 - prescriptive",
        buckling_acceptance="ultimate",
    )
    utilization = plate.get_buckling_results()["Plate"]["Plate buckling"]
    result = {
        "case_id": p["case_id"],
        "version": release,
        "units": "dimensionless",
        "utilization": utilization,
    }
    print(json.dumps(result, allow_nan=False))


if __name__ == "__main__":
    main()
