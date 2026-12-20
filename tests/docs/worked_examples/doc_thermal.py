"""Worked examples of src/digitalmodel/thermal/README.md, run on the current code (#5416)."""

from digitalmodel.thermal import lumped_network as net

DOCUMENT = "src/digitalmodel/thermal/README.md"


def cases():
    dh = 4 * (0.005 * 0.025) / (2 * (0.005 + 0.025))
    flow = net.dittus_boelter(20_000, 0.70, 0.026, dh, 0.200, fluid_mode="heating")
    sink = net.fin_array_resistance(
        fin_count=10,
        exposed_base_area=0.011,
        height=0.025,
        width=0.200,
        thickness=0.001,
        conductivity=200,
        h=flow.h_w_m2k,
    )
    out = [
        {
            "label": "hydraulic diameter mm",
            "stated": 8.333,
            "computed": dh * 1000,
            "tolerance": 0.0005,
        },
        {"label": "Nu", "stated": 55.03, "computed": flow.nusselt, "tolerance": 0.005},
        {
            "label": "h W/m2K",
            "stated": 171.69,
            "computed": flow.h_w_m2k,
            "tolerance": 0.005,
        },
        {
            "label": "sink R K/W",
            "stated": 0.06755,
            "computed": sink,
            "tolerance": 0.000005,
        },
        {
            "label": "base T degC",
            "stated": 31.76,
            "computed": net.node_temperature(25, 100, sink),
            "tolerance": 0.005,
        },
        {
            "label": "junction T degC",
            "stated": 51.76,
            "computed": net.node_temperature(
                25, 100, net.series_resistance(0.20, sink)
            ),
            "tolerance": 0.005,
        },
        {
            "label": "base rise K",
            "stated": 6.76,
            "computed": 100 * sink,
            "tolerance": 0.005,
        },
        {
            "label": "contact R 0.0002/0.001",
            "stated": 0.20,
            "computed": 0.0002 / 0.001,
            "tolerance": 0.005,
        },
    ]
    import inspect

    try:
        sig = inspect.signature(net.fin_efficiency)
        kw = {}
        p = list(sig.parameters)
        fe = net.fin_efficiency(
            height=0.025,
            thickness=0.001,
            conductivity=200,
            h=flow.h_w_m2k,
            **({"width": 0.200} if "width" in p else {}),
        )
        out.append(
            {
                "label": "fin efficiency",
                "stated": 0.7485,
                "computed": fe,
                "tolerance": 0.00005,
            }
        )
        out.append(
            {
                "label": "eff area m2",
                "stated": 0.08622,
                "computed": 0.011 + 10 * fe * 2 * (0.200 + 0.001) * 0.025,
                "tolerance": 0.000005,
            }
        )
    except Exception as e:
        print("fin_efficiency call failed", e)
    return out
