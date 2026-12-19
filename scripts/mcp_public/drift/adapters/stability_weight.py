from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import (
    absolute_stability_margin,
)


def run(a):
    m = absolute_stability_margin(
        a["submerged_weight_n_per_m"],
        a["horizontal_peak_n_per_m"],
        a["lift_peak_n_per_m"],
        a["mu_soil"],
        a["gamma_sc"],
        F_R_N_m=a.get("passive_resistance_n_per_m", 0.0),
        passive_resistance_basis=a.get("passive_resistance_basis"),
    )
    return {k.replace("_N_m", "_n_per_m"): v for k, v in m._asdict().items()}
