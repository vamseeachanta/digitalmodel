# Generic Barge Viscous Roll Damping, Screening Note (example)

**Document:** example of a project note built on the generic roll damping report
(`docs/domains/hydrodynamics/roll-damping/`, I-0500-RD revision 5). The hull is the
synthetic hull-library `generic_barge`; no project data.

## 1 Inputs

The inputs are in `generic_barge_screening.yml`: L 100 m, B 30 m, T 5.0 m (B/T 6.0),
C_B 1.0, KG 7.0 m, box GM, kxx 0.35 B (assumed), A44 0.25 I44 (assumed), sharp bilge,
no keels, 10 deg base roll amplitude.

## 2 Method

Generic report Table 6.4, row 1 (sharp-bilge barge): `barge_roll_damping` (eq. 35 eddy
part plus friction) evaluated at the roll natural frequency of the stated mass. The
sectional Ikeda formula is run as the rounded-bilge alternative (row 2).

## 3 Results

The viscous damping is shown against roll amplitude in Figure 3.1 and by case in
Figure 3.2. The numbers are in `generic_barge_screening.results.json`.

{{FIG:amp}}

***Figure 3.1 – Generic barge: viscous roll damping against amplitude, two inertias***

{{FIG:cases}}

***Figure 3.2 – Generic barge: viscous roll damping by case, 10 deg unless stated***

- The base damping of 19.2 % of critical at 10 deg exceeds a 10 % target; the target
  corresponds to a roll amplitude of 5.2 deg on the base inertia (eddy part taken as
  linear in amplitude).
- The result depends on the assumed inertia: kxx +10 % lowers it to 15.9 %.
- Each input marked assumed is to be confirmed before a value is quoted.
