"""Render the illustrative free-span comparison; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.report import InputReference, write_report
from digitalmodel.code_sensitivity.viv import F105

CASE = dict(direction='cross_flow', od_m=0.5, wt_m=0.05, span_length_m=20.0, e_modulus_pa=200000000000.0, steel_density_kgm3=7800.0, content_density_kgm3=1000.0, water_density_kgm3=1000.0, current_velocity_ms=3.5, seabed_gap_m=0.5, structural_damping=0.015, gamma_on_IL=1.1, gamma_on_CF=1.2, gamma_k=1.15)

if __name__ == "__main__":
    result = code_sensitivity("viv_screening", CASE, F105)
    references = {k: InputReference((v,), "tests/code_sensitivity/test_viv_codes.py: worked case")
                  for k, v in CASE.items()}
    write_report(result, "docs/domains/viv/code-spread-example.html", references=references, revision="r2")
