"""Render the berthing-energy comparison of one bulk carrier; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import write_report

# 50,000 t displacement (40,000 DWT) bulk carrier, quarter-point contact, open berth, Brolsma curve b,
# moderate condition; fender rated at 700 kNm.
CASE = dict(displacement_t=50_000.0, lbp_m=175.0, beam_m=30.0, draft_m=11.0, dwt_t=40_000.0, water_depth_m=13.2,
            contact_x_from_bow_m=43.75, fender_rated_energy_knm=700.0)

if __name__ == "__main__":
    result = code_sensitivity("berthing_energy", CASE, "PIANC WG33 (2002)")
    write_report(result, "docs/domains/mooring/berthing-energy-code-spread.html", revision="r1")
