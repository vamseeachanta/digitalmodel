Dear Vamsee,

There are no scripts for these plots, they were created in Excel, after pasting into a spreadsheet the output from an OrcaFlex vessel response report:
https://www.orcina.com/webhelp/OrcaFlex/Redirector.htm?Vesselresponsereports.htm


The documentation can provide starting points for Python scripts; writing application-specific scripts remains the user’s responsibility.

You can access results from OrcaWave directly using the API by following the guidance here:
https://www.orcina.com/webhelp/OrcFxAPI/Redirector.htm?Pythonreference,Diffraction.htm
Via OrcaFlex, you can access the vessel response report through Python, see here:
https://www.orcina.com/webhelp/OrcFxAPI/Redirector.htm?Pythonreference,OrcaFlexVesselObject.htm
or you could access the OrcaFlex vessel RAO data directly, and for that it would be essential to read the object data page:
https://www.orcina.com/webhelp/OrcFxAPI/Redirector.htm?Pythoninterface,Objectdata.htm

Note that the preferred way to import OrcaWave output into OrcaFlex is to use OrcaFlex model LoadData, per:

import OrcFxAPI
model = OrcFxAPI.Model()
model.LoadData("diffraction.owr")

The call to LoadData will result in an OrcaFlex vessel type and vessel object being created in the OrcaFlex model for each included body in the OrcaWave analysis.


There are also no separate input files for the water depth and damping cases. Each change is the alteration of only a single data item in the OrcaWave data file. The water depth from 100 to 400, and the critical damping value in roll-roll element of the external matrix, between 0 and 36.01e3.

For L01, the OrcaWave data for percentage critical damping was not used, that 36.01e3 value was entered directly instead. In the very first diffraction analysis of the OrcaFlex default vessel, which was done years before OrcaWave existed, that damping value is noted to be approximately 8% of critical, but that percentage might have changed as a result of the improvements to the diffraction mesh that OrcaWave makes possible.



The references provide starting points for the scripting workflow.

Regards,

<vendor support engineer>.
==============================


<vendor support engineer>,

The OrcaWave diffraction analysis is being explored through the L01 Default vessel example.

a/ Please can you let me know or provide brief guidance on how to create the RAOs and QTF plots (below) in the L01? Any existing starter scripts will help. Would like to create these comparisons in 2 workflows as follows:
i/ In OrcaWave directly (before importing into OrcaFlex).
ii/ In OrcaFlex to help compare between already existing models 

b/ Are OrcaWave inputs available for the water-depth sensitivity (100 m versus 400 m) and percentage critical roll damping? At minimum, the critical-damping percentage is needed to reproduce the results.


![alt text](image.png)

![alt text](image-1.png)

==============================

Dear Vamsee,

Automation scripts are generally developed for internal use. At the time of the correspondence, no repository was available for browsing the vendor’s internal automation scripts.

A detailed description of the automation task is needed to identify a matching script. Existing scripts with errors or unexpected behaviour can also be submitted for support.

In case you have not seen it, this page is a good start into the documentation of the Python interface to OrcaWave:
https://www.orcina.com/webhelp/OrcFxAPI/Redirector.htm?Pythonreference,Diffraction.htm

The references provide starting points for the scripting workflow.

Regards,

<vendor support engineer>.
 
T :  +44(0)1229 584742
E :  [email removed]
W:  www.orcina.com
     


==============================

From: Vamsee Achanta [email removed] 
Sent: [date removed]
To: Orcina [email removed]
Subject: OrcaWave | Python Scripts

Dear Support Representative,

Are OrcaWave scripts available for running analyses, post-processing and saving results and plots, similar to the approximately 58 OrcaFlex Python scripts?

Thank you very much,
Vamsee
