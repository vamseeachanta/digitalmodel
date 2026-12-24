"""Common analytic and finest-mesh table for PR #5585, steps 5 and 6."""

from digitalmodel.fea.mesh_machine.plate_benchmark import PlateResult, check_ladder
from digitalmodel.fea.mesh_machine.schema import PlateCase
from digitalmodel.structural.plate_capacity.elastic_bending import square_bending


def comparison_table(
    case: PlateCase,
    *,
    simply_supported: list[PlateResult] | None = None,
    clamped: list[PlateResult] | None = None,
) -> str:
    """Vary only the support. Omit an unavailable native ladder.

    Check case identity, balance and reference tolerances before displaying
    the finest results. Report convergence separately from reference agreement.
    """
    metrics = [
        "Center w (mm)",
        "Center Mx (N mm/mm)",
        "Center My (N mm/mm)",
        "Center σx (MPa)",
        "Center σy (MPa)",
        "Reaction (N)",
        "Edge Mx (N mm/mm)",
        "Edge σx (MPa)",
    ]
    columns = [metrics]
    screens = []
    deflections = []
    for support, results in (
        ("simply_supported", simply_supported),
        ("clamped", clamped),
    ):
        plate = case.model_copy(update={"support": support})
        ref = square_bending(plate)
        analytic = [
            ref.w_mm,
            ref.mx_n_mm_per_mm,
            ref.my_n_mm_per_mm,
            ref.sigma_x_mpa,
            ref.sigma_y_mpa,
            -plate.resultant_n,
            ref.edge_mx_n_mm_per_mm,
            ref.edge_sigma_x_mpa,
        ]
        columns.append(["—" if x is None else f"{x:.6g}" for x in analytic])
        if results is None:
            columns.append(["—" if x is None else "not established" for x in analytic])
            continue
        screen = check_ladder(plate, results)
        label = support.replace("_", " ")
        screens.append(
            f"FE convergence for {label} edges is {screen.status} ({screen.stop_reason})."
        )
        failures = [
            f"{name} ({quantity.reason})"
            for name, quantity in screen.quantities.items()
            if quantity.reason != "converged"
        ]
        if failures:
            screens.append("Unresolved quantities include " + ", ".join(failures) + ".")
        for result, observation in zip(
            results, screen.quantities["w"].history, strict=True
        ):
            w = observation.value
            delta = observation.change_pct
            change = "—" if delta is None else f"{delta:.4f}"
            value = "not established" if w is None else f"{w:.9g}"
            error = (
                "not established"
                if w is None
                else f"{100 * abs((w - ref.w_mm) / ref.w_mm):.4f}"
            )
            deflections.append(
                f"| {label} | {result.divisions} | {value} | {change} | {error} |"
            )
        row = results[-1]
        factor = 6 / plate.design_thickness.mm**2
        edge = row.edge_mx if support == "clamped" else None
        values = [
            row.w_mm,
            row.mx,
            row.my,
            factor * row.mx,
            factor * row.my,
            row.reaction_n,
            edge,
            None if edge is None else factor * edge,
        ]
        columns.append(["—" if x is None else f"{x:.6g}" for x in values])
    if deflections:
        screens.extend(
            [
                "",
                "| Support | Divisions per side | Center w (mm) | Change (%) | Hand error (%) |",
                "|---|---:|---:|---:|---:|",
                *deflections,
                "",
                "Center deflection by mesh. Both successive changes and the finest "
                "absolute percentage error against the hand value must be at most 2%.",
            ]
        )
    return "\n".join(
        [
            "| Quantity | Simply supported analytic | Supported FE 32×32 | Clamped analytic | Clamped FE 32×32 |",
            "|---|---:|---:|---:|---:|",
            *("| " + " | ".join(row) + " |" for row in zip(*columns, strict=True)),
            "",
            "Square plate analytic and FE results. Bending stresses refer to the +z face. "
            "The edge midpoint (0, a/2) applies only to the clamped comparison.",
            *screens,
        ]
    )
