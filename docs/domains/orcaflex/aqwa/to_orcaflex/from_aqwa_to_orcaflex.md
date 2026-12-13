


## Summary

- Set the vessel local Origin and the Center of mass before importing the data.
- SumFrequencyQTFs are not populated. Added .QTF AQWA output file to get this data populated.
- FST Drawings mesh is erased. Do not check "Clear existing data" when importing vessel data.

Files needed:
- .DAT
- .LIS
- .QTF

## Process



- add a new vessel
- Open import vessel

![alt text](image-2.png)


Select the vessel data to import.

![alt text](image-3.png)

Add 2 vessels to the model.

- DO not check "Clear exsiting data" as existing drawing data is cleared.
- 
![alt text](image.png)


The requested data were imported, but with the following warnings:

- The symmetry convention has not been modified. Please ensure this is set to a value appropriate for the imported data.

- The QTF data source frame of reference convention has not been modified. Please ensure this is set to a value appropriate for the imported data.
- Duplicate displacement RAO data were found – only the last set of data in the file has been imported. This can occur if AQWA has reprocessed its hydrodynamic database, since the results are output repeatedly to the .lis file.
- The QTF data source RAO rotation conventions have not been modified. Please ensure these choices are appropriate for the imported data.
- Duplicate load RAO data were found – only the last set of data in the file has been imported. This can occur if AQWA has reprocessed its hydrodynamic database, since the results are output repeatedly to the .lis file.
- Hydrostatic datum position Z has been imported for structure 1, but heel and trim are not provided, and are unchanged from the values present before the import.
- Hydrostatic datum position Z has been imported for structure 2, but heel and trim are not provided, and are unchanged from the values present before the import.
- The imported multibody added mass matrices were 1% asymmetric.
- The imported multibody damping matrices were 5% asymmetric.


The requested data were imported, but with the following warnings:

• The symmetry convention has not been modified. Please ensure this is set to a value appropriate for the imported data.
• The QTF data source frame of reference convention has not been modified. Please ensure this is set to a value appropriate for the imported data.
• Duplicate displacement RAO data were found – only the last set of data in the file has been imported. This can occur if AQWA has reprocessed its hydrodynamic database, since the results are output repeatedly to the .lis file.
• The QTF data source RAO rotation conventions have not been modified. Please ensure these choices are appropriate for the imported data.
• Duplicate load RAO data were found – only the last set of data in the file has been imported. This can occur if AQWA has reprocessed its hydrodynamic database, since the results are output repeatedly to the .lis file.
• Hydrostatic datum position Z has been imported for structure 1, but heel and trim are not provided, and are unchanged from the values present before the import.
• Hydrostatic datum position Z has been imported for structure 2, but heel and trim are not provided, and are unchanged from the values present before the import.
• The imported multibody damping matrices were 5% asymmetric.


## Missing FULL QTFs

If using only .LIS file, the Full QTFs option is not available. To get the Full QTFs option, import the data from the AQWA analysis folder directly. OrcaFlex also seems to utilize the .QTF AQWA output file to import the data.

![no-sumfreq-data](no-sumfreq-data.png)

Alistair,

Importing a separately copied .LIS file did not expose the Full QTFs option.

Importing directly from the AQWA analysis folder appeared to expose the Full QTFs option. OrcaFlex also appeared to use the AQWA .QTF output file during import.

Recommend OrcaFlex program to clearly mention this so that non-naval-architectural users can just  zoom ahead with their analysis. 

The vessel local origin and centre of mass are also being set.

 


Thank you again for the attention.
Vamsee

From: Orcina [email removed] 
Sent: [date removed]
To: Vamsee Achanta [email removed]
Cc: <client engineer> [email removed]
Subject: RE: OrcaFlex Vessel Data | AQWA vs. OrcaWave Interface

Dear Vamsee,

I’ve tried to import the .lis file you sent.  During that process, OrcaFlex parses the data to interrogate which data are present.  The result of that can be viewed using a tabbed sheet on the importation wizard (please see the image attached).  I’m afraid that only the so-called Newman q.t.f. data are present, in addition to the r.a.o’s, added-mass & damping and hydrostatic stiffness.  The full set  of q.t.f. data, in which sum-frequency q.t.f’s would reside, are not present.  

Sum-frequency q.t.f. data are important (necessary really) for modelling floating objects such as tension-leg platforms.  Because the loading is at a frequency which is the sum of a pair of frequencies, they have important implications for ‘ringing’ vibration of t.l.p. tethers.  Your model seems to be a barge though.  Were you thinking that you need them?  
 
Before diffraction-data import, specify the distances in vessel-local coordinates between the OrcaFlex vessel drawing origin (the red x, y and z axes) and the actual vessel centre of mass.

These offsets define the required origin relationship for the import.

Yours sincerely,
Alistair Arnott
