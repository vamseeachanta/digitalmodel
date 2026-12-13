## Key Lessons

The key lessons learnt for use of AQWA are given in this document.

### Summary

### Share Topology Usage

- For grouping structures as single entity so they can more together in AQWA

### Internal Lid

- DECK2
- format

<code>

</code>

### Starting position

- Stability run
- run dynamic run

Either positions can be

- Explicityly defined
- From a previous run (RESTART)

### Working in Workbench

### References

<https://www.inas.ro/en/ansys-structures-aqwa>

 ANSYS AQWA Documentation link

<https://ansyshelp.ansys.com/account/secured?returnurl=/Views/Secured/prod_page.html?pn=Aqwa&pid=Aqwa&lang=en>

#### Communications - Shared Topology Usage

From: <vendor support engineer> [email removed]
Sent: [date removed]
To: <client engineer> [email removed]; Vamsee Achanta [email removed]
Subject: RE: ANSYS AQWA | Ship Pier Tutorial

Aqwa does not have this Prime Mesh method functionality.

Shared Topology is a way to share nodes across geometric topology that is coincident, rather than using contact or joints. This is separate from physics and applies to all physics. In the case <client engineer> is talking about, ST is provided by the Prime Mesh method, so you don?t use ST in SpaceClaim.

<vendor support engineer>
DRD Technology
Technical Support: 918.743.3013 x 1
Office: [direct line removed]

From: <client engineer> [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]; <vendor support engineer> [email removed]
Subject: RE: ANSYS AQWA | Ship Pier Tutorial

Vamsee,

If you are meshing in ANSYS Mechanical, there is another solution that can overcome lack of shared topology and (perhaps more importantly) inaccuracies (e.g. gaps or overlaps) in the geometry: ?Batch Connections? (pre 2024) or ?Automatic (PrimeMesh)? in 2024.  Shared topology isn?t necessary anymore.

<vendor support engineer>,

Do you see a clear advantage to Shared Topology?

Thanks,

<client engineer>

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: <vendor support engineer> [email removed]
Cc: <client engineer> [email removed]
Subject: RE: ANSYS AQWA | Ship Pier Tutorial

Thank you ? like the confidence of the single line answer.

What does Share Topology mean physically, and where is its role in SpaceClaim geometry explained? The initial expectation was that SpaceClaim handled geometry only, although the topology setting also affects the analysis.

From: <vendor support engineer> [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Subject: RE: ANSYS AQWA | Ship Pier Tutorial

In the pier component entity in SpaceClaim, go to the properties panel and set Share Topology to Share.

<vendor support engineer>
DRD Technology
Technical Support: 918.743.3013 x 1
Office: [direct line removed]

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: <vendor support engineer> [email removed]
Subject: RE: ANSYS AQWA | Ship Pier Tutorial

<vendor support engineer>,

The SpaceClaim model has a single component for the pier, lid and base, but import into a dedicated multibody part in Workbench failed. This may have contributed to multiple problems.

The .dat or Workbench file for the recreated tutorial was requested to review the model setup.

Thank you,
Vamsee

From: <vendor support engineer> [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Subject: RE: ANSYS AQWA | Ship Pier Tutorial

Vamsee,

The tutorial was recreated as described, and the global-position RX/Y/Z output on the final slide was reproduced.

The pier bodies, including the base and lid, are outside a multibody part. The Pressure and Motions output indicates that the pier is bobbing in the water, contrary to the intended behaviour. This may contribute to downstream issues.

#### Reference - Working in Workbench, .dat files

<vendor support engineer>,

Thank you very much again for the prompt response. Never even realized till your email that there are 3 AQW folders in hr_wave run.

The explanation addressed the requested model-setup details.

Vamsee

From: <vendor support engineer> [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Subject: RE: ANSYS AQWA | Ship Pier Tutorial

Vamsee,

For the full project:

For each system, if you right click on Solution > General Solver Input File, you can then navigate down the project folders to find the .dat files. Note that each system has its own directory, i.e., AQW, AQW-1, AQW-2, etc. Example:

\02_s03_hr_wave_files\dp0\AQW\AQW\AQ\Analysis\Analysis.dat
\02_s03_hr_wave_files\dp0\AQW\AQW\AQ\Analysis\Equilibrium.dat
\02_s03_hr_wave_files\dp0\AQW-2\AQW\AQ\Analysis\TimeResponse.dat

Those are the three inputs files for the diffraction, stability, and time response, in that order. These files have differences and reference the one before it for the latter two if you look at the RESTART line.

For each project:

Comparison of Analysis.dat between the s01 and s03 cases shows small differences. Notepad++ with the Compare plugin identified the following differences:

#### Communications - Slow Drift Problem
