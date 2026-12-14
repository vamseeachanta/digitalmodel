
If the customer is looking to create a single input file containing all of these structures, the best approach is to use the Aqwa Workbench editor, which allows you to import existing Aqwa dat files into the model. To do this:

    - Create a Hydrodynamic Diffraction system on the Workbench Project Schematic;
    - Create or import some simple geometry (just so that we can open the Aqwa editor);
    - Once the editor has opened, right-click on the Model object in the Outline tree and 'Insert from Aqwa Model Data File';
    - Once you have selected the first dat file, you will be asked 'Do you want to add another Aqwa Model Data File?' - click No to this, as the editor would be expecting the same geometry but with some additional data (e.g. environment definition);
    - Right-click on Model and 'Insert from Aqwa Model Data File' for each of the remaining Aqwa input files, until all of the geometries are included in the Aqwa editor;
    - Suppress the original simple geometry, assuming you do not want to include it in the final model.

Note that you are not able to move the structures once they have been imported, and MSTR cards are not considered in the data import (i.e. Deck 1 node positions are unmodified). However, you can use Starting Positions objects to re-position the structures in a Hydrodynamic Response analysis. Also note you are not able to modify the mesh that was defined in each Aqwa dat file. You should check that all of the relevant data has been imported; some data (e.g. Wave Directions, Wave Frequencies) are not included in the import. The structure numbering will not be preserved, but you can see the new structure numbers in the Hydrodynamic Diffraction Structure Selection details.

Alternatively, if the customer is intending to combine all of the existing hydrodynamic databases into one analysis, this can be done using the FILE/CPDB/CSTR data records from the FDR data category (Deck 6), see the Aqwa Reference Manual or more info. The dat files will need to be combined into a single definition of nodes, elements etc., either by manually copying/pasting the data or by using the Aqwa Workbench method described above. Then the FILE/CPDB/CSTR commands are used to merge the hydrodynamic databases (Aqwa hyd files) from each previous analysis into a single database for subsequent use in response calculations.
Let me know if you have any follow-up questions on this, or if this covers what you wanted to do.

Best regards,
<vendor support engineer>
DRD Technology
ANSYS Elite Channel Partner
Support: (918) 743-3013 x1 / [email removed]
Desk: [direct line removed]

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: <vendor support engineer> [email removed]
Cc: <client engineer> [email removed]
Subject: RE: AQWA | Multiple Structure files imported into 1 model

Thank you for the prompt responses <vendor support engineer>.

Practical modular usage examples are few and far between anywhere in the AQWA documentation.

From: <vendor support engineer> [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Cc: <client engineer> [email removed]
Subject: RE: AQWA | Multiple Structure files imported into 1 model

A new support case [number removed] was opened with Ansys; its response was pending at the time of the correspondence.

Best regards,
<vendor support engineer>
DRD Technology
ANSYS Elite Channel Partner
Support: (918) 743-3013 x1 / [email removed]
Desk: [direct line removed]

From: <vendor support engineer>
Sent: [date removed]
To: Vamsee Achanta [email removed]
Cc: <client engineer> [email removed]
Subject: RE: AQWA | Multiple Structure files imported into 1 model

Hi Vamsee,

I?ll pose this question to the AQWA folks at Ansys.

Does this mean you had no further questions on the previous topic? (See attached.)

Best regards,
<vendor support engineer>
DRD Technology
ANSYS Elite Channel Partner
Support: (918) 743-3013 x1 / [email removed]
Desk: [direct line removed]

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: support [email removed]
Cc: <client engineer> [email removed]
Subject: AQWA | Multiple Structure files imported into 1 model

Dear Customer Service,

Separate diffraction runs were performed in individual files:
FST1 Structure: Draft 1.dat, Draft 2.dat, Draft 3.dat (3 RAO files)
FST2 Structure: Draft 1, Draft 2, Draft 3 (3 RAO files)
Connecting structures: 12 off non diffracting.
LNGC Structure: Draft 1, Draft 2 ( 2 files)

The intended workflow is to import these components into a single file to prepare and run the main model.

a/ Can the individual files be imported, from geometry through analysis data, without changing structure numbering?
b/ Can each imported model be offset? Approximate positions are known before import.
c/ Combination in either Workbench or a .dat file is an option.

Thank you,
Vamsee
