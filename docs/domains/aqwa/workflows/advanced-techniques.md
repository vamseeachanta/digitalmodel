## Introduction

For AQWA Advanced concepts. For introduction concepts, see [Intro concepts](../getting-started/introduction.md)

The AQWA programs (Line, Librium, Fer, Drift, Naut) are listed in the [AQWA overview](../getting-started/aqwa-overview.md).

### References

<https://www.inas.ro/en/ansys-structures-aqwa>

 ANSYS AQWA Documentation link

<https://ansyshelp.ansys.com/account/secured?returnurl=/Views/Secured/prod_page.html?pn=Aqwa&pid=Aqwa&lang=en>

### Damping

#### Negative generalized damping

Use the internal Lid.
for example, for structure 1, use ILID using command below.
<code>
     1ILID AUTO
</code>

Warning message:
<code>
 ----------------------------------------------------------------------------------------------------------------

**** ANALYSIS WARNING **** Negative generalized damping = -0.10 is detected at frequency =1.41 rad/sec,
                            for the mode with the 1st 4 dominant motions of
                            Str#1 Z:-1.00 , Str#1 X:0.01 , Str#1 RY:-0.00 , Str#1 RZ:0.00
 --------------------------------------------------------------------------------------------------------

</code>

#### Frequency analysis: Added damping

Reza: In case you want to add additional damping, I'd recommend you use the values that you get from the radiation damping in diffraction analysis. I use those values and it damped away the shock.

This damping may not carry into further restart analysis. This need to be reviewed and added to the restart analysis.
These are all DECK 7 - entiries.

FIAM - Frequency independent added mass
FIDA - Frequency independent added mass

- FIDP - Frequency independent damping
- FIDD - Frequency independent damping

For restart runs, FIDP and FIDD are typically imported from previous analysis when using WFRQ in DRIF analysis

FIDP,FIDD,  - Works only for diffraction analysis
DDEP (and MDIN) ? works only for static analysis.

