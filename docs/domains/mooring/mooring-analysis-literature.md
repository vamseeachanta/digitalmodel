# Mooring analysis literature and calculation basis

WRK-5062 · [Method selection and worked study](mooring-analysis-method-selection.md)

A grounded chain can support a large horizontal pull while transferring no
vertical force to the anchor. As the last link lifts off, that boundary
condition disappears. A second limit concerns time scale. An offset sweep
captures the changing geometry, but wave-frequency line inertia and drag can
dominate the tension cycles. The strength and fatigue calculations therefore
take independent load inputs.

## From chain weight to restoring force

The free-body balance in [MIT lecture 12](https://ocw.mit.edu/courses/2-019-design-of-ocean-systems-spring-2011/46b0b71b545a7918c43d32e025b56e6c_MIT2_019S11_MD1.pdf)
and the [Vryhof Anchor Manual, eighth edition, 2018, p. 142](https://3274142.fs1.hubspotusercontent-na2.net/hubfs/3274142/2020%20Brochures%20and%20Visuals/v.002_Vryhof%20Manual_for%20web.pdf#page=142)
give two useful ways to specify the same catenary, by horizontal pull or by
top tension. Take an inextensible line of length $L$ on a horizontal bed with
no friction, current, bending or point loads. The fairlead is $z$ metres
above the anchor. The module stores submerged mass per length $m'$ in kg/m
as `weight_water`. Its downward force is $w=9.81m'/1000$ kN/m.

At arc distance $s$ from touchdown the horizontal force $H>0$ is constant,
vertical force $V=ws$ and slope $dz/dx=V/H$. Integration from the horizontal
tangent gives the following relations, with $a=H/w$ in metres.

$$
z=a(\cosh(x/a)-1),\qquad s=a\sinh(x/a),\qquad
T=\sqrt{H^2+(ws)^2}=H+wz.
$$

At the fairlead $T$ is the top tension in kN. Given $T>wz$, set $H=T-wz$.
Given the anchor-to-fairlead plan distance $X$, solve the last equation below
for $H$ using the full length, including the grounded part $L-s$.

$$
s=\sqrt{z^2+2az},\qquad x=a\,\operatorname{acosh}(1+z/a),\qquad X=L-s+x.
$$

The grounded solution needs $w>0$, $0<z<L$ and
$L-z<X\le X_{\rm lift}$. At lift-off $s=L$,
$a_{\rm lift}=(L^2-z^2)/(2z)$ and
$X_{\rm lift}=a_{\rm lift}\operatorname{acosh}(1+z/a_{\rm lift})$.
At smaller reaches than the lower limit, slack line can pile up on the bed.
Above the upper limit the suspended line can load the anchor vertically.
[Jonkman (2007), §2.5](https://digital.library.unt.edu/ark:/67531/metadc896062/m2/1/high_res_d/921803.pdf#page=59)
retains stretch and distinguishes seabed contact from full suspension.
[DNV-RP-E302, April 2017, amended October 2021](https://www.dnv.com/energy/standards-guidelines/dnv-rp-e302-design-and-installation-of-plate-anchors-in-clay/)
covers plate anchors in clay. Its geotechnical checks need soil, load
inclination and installation data beyond this line calculation.

## Spread geometry and dynamics

[Hall (2024), *Energies* 17, 3155](https://doi.org/10.3390/en17133155)
derives analytic stiffness matrices for quasi-static moorings. For surge
alone at fixed sway, yaw and rise, differentiation gives

$$
k_r=\frac{dH}{dX}=\frac{w}{\operatorname{acosh}(1+z/a)-2z/s},\qquad
F_x=\sum_i H_i c_i,\qquad
K=-\frac{dF_x}{dq}=\sum_i\left[k_{r,i}c_i^2+\frac{H_i}{X_i}(1-c_i^2)\right].
$$

Here $q$ is vessel surge in m, $c_i$ is the direction cosine from fairlead
to anchor along global x, $F_x$ is force on the vessel in kN and $K$ is
stiffness in kN/m. A transverse line contributes $H/X$ as it turns.
The tangent follows the inextensible solve. The separate series estimate
$1/k=1/k_r+s/EA$ uses axial rigidity $EA$ in kN and omits elastic coupling.

[Faltinsen (1990), *Sea Loads on Ships and Offshore Structures*, chapters 5 and 8](https://assets.cambridge.org/97805214/58702/frontmatter/9780521458702_frontmatter.pdf)
connects drift excitation to station keeping. Around a balanced mean
position, a [forced oscillator](https://web.mit.edu/8.Math/www/lectures/lec4/1.4.5.pdf)
gives a fast check on sensitivity to slowly varying excitation. With effective
mass $M$ in tonnes including added mass, damping ratio $\zeta>0$ and force
$P\cos(\omega t)$ in kN, the undamped frequency is $\omega_n=\sqrt{K/M}$
in rad/s and $r=\omega/\omega_n$.

$$
M\ddot q+2\zeta M\omega_n\dot q+Kq=P\cos(\omega t),\qquad
A=\frac{P/K}{\sqrt{(1-r^2)^2+(2\zeta r)^2}},\qquad
\phi=\operatorname{atan2}(2\zeta r,1-r^2).
$$

The steady response is $A\cos(\omega t-\phi)$. Compare the tangent with the
nonlinear restoring force at both excursion limits. A change of contact
regime, strong coupling or large stiffness variation invalidates this model.
[Hall and Goupee (2015)](https://doi.org/10.1016/j.oceaneng.2015.05.035)
found that quasi-static loads underpredicted fatigue in their DeepCwind
tests. Their lumped-mass comparison supports using dynamic line histories
for fatigue. It supplies no universal amplification factor.

## Line strength and sizing

The following editions define the study. The [API catalogue](https://www.api.org/products-and-services/standards/digital-catalog)
also lists a fourth edition. Check the project edition before applying any
limits. Each component needs its own design load and available strength,
including applicable wear, corrosion and termination effects.

- [API RP 2SK, third edition, October 2005 with 2008 addendum](https://www.api.org/-/media/files/publications/2023_catalog/explorationproduction2023.pdf#page=7),
  §5.1.3 and §7.2 Table 5. Let $p$ be the allowed percentage of minimum
  breaking strength (MBS). In quasi-static and dynamic order, the intact
  limits are 50% and 60%, the damaged limits 70% and 80%. A maximum $T_{max}$
  in kN requires $MBS\ge100T_{max}/p$. Utilization is required over supplied
  MBS, with equality allowed. Use the percentages directly. The rounded
  reciprocal 1.67 would reject a load exactly at 60%. The rows assume
  inspection, maintenance and equivalent connecting hardware strength.
- [DNV-OS-E301, *Position mooring*, July 2021](https://www.dnv.com/rules-standards/),
  Ch.2 Sec.2 [2.5–2.6], [3] and [4.1–4.3], Tables 1–2.
  The [RIFLEX capacity equation, §5](https://simasite.azurewebsites.net/docs/latest/riflex/sima/context/DNV_OS_E301CapacityCheck.html)
  independently identifies the load split. For a redundant permanent system
  with time-domain loads, $u=(\gamma_p T_p+\gamma_e T_e)/S_C<1$.
  $T_p$ is pretension, $T_e$ the characteristic environmental increment
  excluding pretension and $S_C$ the characteristic capacity, all in kN.
  In the ultimate limit state (ULS), $\gamma_p=1.20$ and $\gamma_e$ is
  1.45 or 1.90 for consequence class 1 or 2 respectively. For the accidental
  limit state (ALS) the corresponding factors are 1.00 and 1.10 or 1.45.
  Class 2 addresses more severe potential consequences of failure. Selection
  belongs to the design basis. Mobile, nonredundant and frequency-domain
  cases need separate provisions.

A damaged case needs loads recalculated with a line absent. Neither row
selection nor dividing total load among survivors predicts break transients.
The strength result is a capacity boundary. A change in chain size changes
weight and stiffness, so each candidate needs a new response calculation.

## Common studless chain fatigue

Use peak-to-trough tension ranges $\Delta T_j$ in kN and occurrence-weighted
cycle counts $n_j$ for a stated exposure. For each bin compute cycles to
failure $N_j$ and sum damage $D=\sum_j n_j/N_j$ (Palmgren–Miner).
Annual bins imply a nominal life $1/D$ years for repeated exposure and
positive damage. Both functions return unfactored tension damage.

| Basis | Cycles to failure | Required inputs and limitations |
|---|---|---|
| API RP 2SK (2005) §§6.1–6.2.1, Eq. 6.2, Table 3 | $N=316(\Delta T/RBS)^{-3}$ | For ORQ, R3, R4 and R4S links use same-size ORQ common-link MBS as reference strength $RBS$ in kN. Account for wear per §7.6. Section 7.5 requires at least three times service life. |
| DNV-OS-E301 (2021) Ch.2 Sec.2 [6.1–6.4], Table 4 | $N=6.0\times10^{10}(\Delta\sigma)^{-3}$ | Seawater, nominal range $\Delta\sigma=1000\Delta T/(\pi d^2/2)$ in MPa across both legs. Input $d$ in mm after half the corrosion allowance per [6.4.2]. |

Table 1. Two distinct fatigue resistance models for the same counted ranges.

The API curve excludes connectors and other materials in this implementation.
The DNV fatigue limit state also needs bending at constrained links and the
applicable safety factor under [6.3] and [6.5]. The example lacks installation
history, adjacent-line damage and inspection evidence for a full assessment.
See the [academic index](../../research/mooring-academic-references.md)
for cycle counting, chain tests and soil interaction studies.
