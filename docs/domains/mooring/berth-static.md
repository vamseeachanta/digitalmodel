# Static berth mooring solver

**Screen a berth by hand calculation before a dynamic mooring model is built.** `digitalmodel.subsea.mooring_analysis.berth_static.solve_berth` finds the surge, sway and yaw offset at which steady wind and current are balanced by the lines and fenders.

Method references: OCIMF MEG4 (2018), 9.3.4.1 (static mooring analysis, 30 s mean wind); PIANC MarCom WG 153B (2022), chapter 7. The wind and current loads are inputs; take them from the wind and `current_loads` modules.

## Model

| Part | Behaviour |
|---|---|
| Line | Straight, weightless, tension-only. Tension from a load-strain law (`LoadStrain`, points from (0, 0), last slope continues). The unstressed length is set so the tension at the design position equals the pretension |
| Fender | Compression-only. Reaction R from a deflection-reaction curve; the deflection is the initial deflection plus the outward movement of the ship's side at the fender position, with yaw. No friction, so the force on the ship is normal to its side (R off the berth and R tan(yaw) along it), which keeps the stiffness symmetric |
| Load | Steady kN and kN m at the reference point, fixed in the world frame |
| Motion | Surge, sway and yaw only. Fairlead heights stay as given |

Table 1. Model of the static berth solver.

The load is stepped up from zero, and each step solved by least squares. A residual above the tolerance raises `StaticSolveError`. At zero load the design position comes back only if pretension and fender deflection already balance there (see `balance_pretension`); `initial_imbalance` reports the unbalanced load at the design position.

## Checks in the tests

Hand-worked: a surge pair (offset L0 Fx / 2EA, tensions 50 ∓ Fx/2, forward line slack at 120 kN); a breast pair with a fender (sway Fy / 5010 m for the given stiffnesses, lines slack when pushed toward the berth, fender open when pulled off); a non-linear law. For small loads on an uneven plan with a yaw moment, the offsets match K⁻¹F from `berth_stiffness` (within 2 %, the plan is not in balance at the design position). On a plan in balance with preloaded fenders, the stiffness found from ±small loads is symmetric (Maxwell–Betti), its surge-yaw term is minus the total fender preload (−100 kN m/m by hand), and it matches `berth_stiffness` to 1 part in 10⁵. Each load step is solved for the increment from the last step, so a start a round-off away from zero still moves.

Not modelled: heave, roll and pitch, line weight and sag, friction at fairleads and fenders, wind and current that change with yaw, dynamic effects.
