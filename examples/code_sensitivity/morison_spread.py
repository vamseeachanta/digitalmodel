"""Render the illustrative Morison comparison; run from the repository root."""
from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.morison import API
from digitalmodel.code_sensitivity.report import InputReference, write_report

# Jacket leg, four legs end-on; Wheeler stretching. Hand working: tests/code_sensitivity/test_morison_codes.py.
CASE = dict(diameter_m=1.5, water_depth_m=40.0, wave_height_m=5.0, wave_period_s=9.0, current_speed_ms=0.6,
            roughness_m=0.02, surface="rough", storm_type="extratropical", kinematics_factor=0.95,
            structure="four_leg_end_on", stretching="wheeler", psi_high_kc=None)

if __name__ == "__main__":
    result = code_sensitivity("morison_member", CASE, API)
    references = {k: InputReference((v,), "tests/code_sensitivity/test_morison_codes.py: worked case")
                  for k, v in CASE.items()}
    write_report(result, "docs/domains/wave/code-spread-example.html", references=references)
