| Case | Verdict | 1 Balance | 2 Grid (GCI) | 3 Comparison (V&V 20) | 4 Range guard |
|---|---|---|---|---|---|
| mesh_topology cavity (hex) | **verified** | pass | pass | verified (not validated) | pass |
| HT-01 tall cavity | **rejected** | pass | fail | withheld | n/a |
| DC-07b cooler boundary | **rejected** | fail | withheld | withheld | n/a |

Balance per run:

| Case | Run | Imbalance (%) | Limit (%) | Status |
|---|---|---:|---:|---|
| mesh_topology cavity (hex) | hex-fine | 0.02296 | 0.5 | pass |
| mesh_topology cavity (hex) | hex-medium | 0.0006609 | 0.5 | pass |
| mesh_topology cavity (hex) | hex-coarse | 0.0008769 | 0.5 | pass |
| HT-01 tall cavity | fine | 0 | 0.5 | pass |
| HT-01 tall cavity | medium | -0.04042 | 0.5 | pass |
| HT-01 tall cavity | coarse | -0.2011 | 0.5 | pass |
| DC-07b cooler boundary | cooler_balance-coarse, 4000 it | -2.672 | 1.0 | fail |
| DC-07b cooler boundary | cooler_balance-medium, 4000 it | -7.884 | 1.0 | fail |
| DC-07b cooler boundary | cooler_balance-fine, 4000 it | -29.64 | 1.0 | fail |
| DC-07b cooler boundary | cooler_balance-coarse, 8000 it | -2.644 | 1.0 | fail |
| DC-07b cooler boundary | cooler_balance-medium, 8000 it | -3.859 | 1.0 | fail |
| DC-07b cooler boundary | log_load-coarse, 4000 it | -1.228 | 1.0 | fail |
| DC-07b cooler boundary | log_load-medium, 4000 it | -1.109 | 1.0 | fail |
| DC-07b cooler boundary | log_load-fine, 4000 it | -4.987 | 1.0 | fail |

Grid and comparison per quantity:

| Case | Quantity | Observed p | GCI fine (%) | u_num | Grid | Reference | E | u_val | \|E\| > 2 u_val | Comparison |
|---|---|---:|---:|---:|---|---|---:|---:|---|---|
| mesh_topology cavity (hex) | Nu_avg | 1.804 | 0.2716 | 0.0123 | pass | numerical benchmark | 0.0097 | 0.02573 | False | verified (not validated) |
| mesh_topology cavity (hex) | u_max | 1.889 | 0.07837 | 0.02725 | pass | numerical benchmark | 0.0388 | 0.1758 | False | verified (not validated) |
| mesh_topology cavity (hex) | v_max | 1.989 | 0.2437 | 0.1669 | pass | numerical benchmark | -0.1212 | 0.3814 | False | verified (not validated) |
| HT-01 tall cavity | nusselt | n/a | n/a | n/a | fail | experiment | n/a | n/a | n/a | withheld |
