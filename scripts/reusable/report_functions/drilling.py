"""Reviewed scalar calls for static well screens, including the F1 and F2 probes."""

from dataclasses import asdict

from digitalmodel.well.drilling.masp import bottom_hole_pressure, masp_screen, masp_shoe

UNITS = {
    "WD": "ft",
    "TD": "ft",
    "D_shoe": "ft",
    "h_i": "ft",
    "D_h": "in",
    "D_p": "in",
    "MW": "ppg",
    "FG": "ppg",
    "rho_i": "ppg",
    "rho_sw": "ppg",
    "dMW_ob": "ppg",
    "dFG": "ppg",
    "f_hc": "fraction",
    "P_app": "psi",
}


def screen(**inputs):
    values = asdict(masp_screen(**inputs))
    del values["basis"]
    return values


def shoe_probe(**inputs):
    shoe = masp_shoe(inputs["D_shoe"], inputs["FG"], inputs["MW"], inputs["dFG"])
    return {
        "f1_shoe_fg_below_mw_psi": shoe,
        "f1_shoe_broken_down": masp_screen(**inputs).shoe_broken_down,
    }


def overbalance_probe(MW, TD, dMW_ob):
    try:
        bottom_hole_pressure(MW, TD, dMW_ob)
    except ValueError as exc:
        if str(exc).startswith("dMW_ob"):
            return {"f2_overbalance_refusal": f"ValueError: {exc}"}
        raise
    raise ValueError("Expected refusal of overbalance at or above MW")


RESULT_UNITS = {
    "masp_psi": "psi",
    "governing_case": "case",
    "bottom_hole_psi": "psi",
    "shut_in_surface_psi": "psi",
    "mud_column_holds_well": "flag",
    "mudline_differential_psi": "psi",
    "masp_partial_psi": "psi",
    "masp_full_psi": "psi",
    "masp_shoe_psi": "psi",
    "shoe_broken_down": "flag",
    "influx_volume_bbl": "bbl",
    "annulus_below_mudline_bbl": "bbl",
    "f1_shoe_fg_below_mw_psi": "psi",
    "f1_shoe_broken_down": "flag",
    "f2_overbalance_refusal": "exception",
    "masp_shoe": "psi",
    "bottom_hole_pressure": "psi",
}

FUNCTIONS = {
    "bottom_hole_pressure": bottom_hole_pressure,
    "masp_shoe": masp_shoe,
    "masp_screen": screen,
    "shoe_probe": shoe_probe,
    "overbalance_probe": overbalance_probe,
}
