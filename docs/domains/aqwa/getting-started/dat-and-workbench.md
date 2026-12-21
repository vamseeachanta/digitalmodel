### Introduction

The software is diverges in dat and workbench routes.  

At times working in dat files has significant advantages eg. Working with external-force has many manual steps, easier batch processing, more version control  etc.

This document provides guidance to work between .dat and workbench files.

### Summary

### Preparing Mesh in Workbench

- Prepare geometry in Spaceclaim
- Import geometry in Workbench
- Prepare mesh in Workbench
  - Size should be appropriate for the solution
  - Define internal lid and external lid appropriately
  - Define mesh size such that the range of frequency is captured.
- Get the mesh from the .dat file

### Understanding Workbench

Explanation

- _files\dp0\AQW\AQW\AQ\Analysis\Analysis.dat : A4 analysis .dat file
- _files\dp0\AQW-1\AQW\AQ\Analysis\Equilibrium.dat : B4 analysis .dat file (Equilibrium or stability analysis)
- _files\dp0\AQW-2\AQW\AQ\Analysis\TimeResponse.dat : C4 analysis .dat file (time domain analysis)

- Associated error files are given with the same filename as the analysis file however with .mes extension. For example,
  - _files\dp0\AQW\AQW\AQ\Analysis\Analysis.mes

- Note the above expanation is valid only if no parametric analysis is performed i.e. only 1 design point. If multiple design points are used, the above dp0 reference folder needs to be changed.

![Screenshot](../assets/wb_vs_dat.png)

### Workbench to .dat

The .dat file in a Workbench analysis is created each time the solve button is selected.

### Dat to Workbench

**Investigation ongoing**
To import data from an Aqwa solver input file:

- Create a new Workbench project and add a a Hydrodynamic Diffraction system, and any linked Hydrodynamic Response systems as required, to the Project Schematic.

- Attach a geometry, or a dummy geometry, to the system and open the Aqwa editor.
  - Can existing geometry be suppressed while retaining the other geometry?
  - SpaceClaim geometry did not import properly. Can a neutral CAD format be used?
  
- Perform analysis.

Reference:

- [AQWA User Manual](https://www.sharcnet.ca/Software/Ansys/16.2.3/en-us/help/aqwa/aqwa_user.pdf), Section 5.12

### Communications

<vendor support engineer>,

Thank you for response. Looks like the software is diverges in dat and worbbench routes.  Sometimes working in dat files has significant advantages eg. Working with external-force has many manual steps, easier batch processing, more version control  etc.

Now the follow up questions:
a/ For the .dat file route, what GUI-based post-processing options are available? Result graphs were accessible, but time-trace animations were difficult to obtain. Which AQWA manual sections describe these routes?

b/ .dat to Workbench: after a .dat file is prepared (e.g. a simple run):
  i/ Can Workbench import the .dat file, or can the .dat and associated output files be copied manually to obtain the output?

Thank you,
Vamsee

From: <vendor support engineer> [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Subject: RE: AQWA | .DAT and WB

Vamsee,

a. No. Those files are generated every time you hit the solve button. Any manual changes to the input file are not retained or used for the solve.
b. There is not a method to do this.
c. There is not a method to do this.

In general, once you start working with the input file directly, you are relegated to working outside of Workbench.

<vendor support engineer>
DRD Technology
Technical Support: 918.743.3013 x 1
Office: [direct line removed]

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: support [email removed]
Subject: AQWA | .DAT and WB

Dear Support Representative,

The following questions concern exchange between AQWA .dat files and Workbench:
a/ Does editing the .dat file in the AQW folder update the Workbench model?
b/ What is the shortest route to view results from a completed AQWA .dat run in Workbench?
c/ What is the shortest route to load an AQWA .dat file into Workbench?

Thank you,
Vamsee
