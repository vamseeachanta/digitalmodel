from digitalmodel.weather_window.workflow import assess_weather_window


def run(a):
    r = assess_weather_window(
        a["hs_series_m"],
        a["hs_limit_m"],
        a["required_duration_hours"],
        a["time_step_hours"],
        a.get("required_workability_pct"),
    )
    # glue: key renames and upper-case verdict only
    return {
        "pass_fail": r["screening_status"].upper(),
        "operation_fits_a_window": r["operation_fits_window"],
        "workability_pct": r["workability_pct"],
        "record_hours": r["record_hours"],
        "number_of_windows": r["num_windows"],
        "number_of_windows_long_enough": r["num_viable_windows"],
        "longest_window_hours": r["longest_window_hours"],
        "mean_window_hours": r["mean_window_hours"],
        "p10_window_hours": r["p10_window_hours"],
        "p90_window_hours": r["p90_window_hours"],
    }
