> **Note**: OrcaWave is a **frequency-domain** diffraction/radiation solver (`OrcFxAPI.Diffraction`).
> It is NOT the same as OrcaFlex (`OrcFxAPI.Model`), which is a time-domain dynamics solver.
> Both use `import OrcFxAPI` but serve different purposes.
> OrcaWave produces `.owr` results (RAOs, added mass, QTF); OrcaFlex produces `.sim` time histories.

=========================================

From: Orcina [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Cc: <client engineer> [email removed]
Subject: RE: OrcaFlex Vessel Data | AQWA vs. OrcaWave Interface

Vamsee

OrcaFlex can import AQWA output directly, and has been able to do so for many years. This is documented here:

<https://www.orcina.com/webhelp/OrcaFlex/Redirector.htm?Importinghydrodynamicdata.htm>
<https://www.orcina.com/webhelp/OrcaFlex/Redirector.htm?Importinghydrodynamicdata,AQWA.htm>

OrcaFlex can import OrcaWave data directly. The two programs share a developer, which supports direct integration. AQWA data can also be imported, although the correspondence indicated fewer import issues with OrcaWave data.

Are starting examples available for OrcaWave hydrodynamic analysis through both the GUI and the Python interface, similar to the OrcaFlex examples linked below?
<https://www.orcina.com/resources/examples/>

If you follow the link that you provided you will find a number of examples dedicated to diffraction.

For the Python interface to OrcFxAPI, again there is documentation. There is the main reference documentation here: <https://www.orcina.com/webhelp/OrcFxAPI/>

A more discursive guide is available at <https://www.orcina.com/resources/documentation/>: An introduction to the Python interface to OrcaFlex. Despite the title, it also covers OrcaWave, which is treated as part of the broader OrcaFlex family.

Best regards,

<vendor support engineer>

=========================================

Dear Support Representative,

Sub: OrcaFlex Vessel Data | AQWA vs. OrcaWave Interface

Can OrcaFlex directly import hydrodynamic output from the following programs, or are displacement RAOs, load RAOs and QTFs required in a grid format?
a/ Aqwa output (Project already has this data)
b/ OrcaWave output (Project did not run OrcaWave)

Are starting examples available for OrcaWave hydrodynamic analysis through both the GUI and the Python interface, similar to the OrcaFlex examples linked below?
<https://www.orcina.com/resources/examples/>

Thank you,
Vamsee
