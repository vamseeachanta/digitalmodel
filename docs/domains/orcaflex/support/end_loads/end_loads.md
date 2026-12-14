Dear Vamsee,

The supplied model was reviewed to address the end-load question.

A run in OrcaFlex 11.5b did not reproduce the exact quoted values at t = 6918.25s, but showed the same behaviour: EndB force components (Lx, Ly, Lz) did not match EndB Effective Tension.

The screenshot below shows the results from that run at t = 6918.25s.

![alt text](image-1.png)

The attached spreadsheet confirms the following relationships:
•	The magnitude of the End Force components (Lx, Ly, Lz, bottom right in the image) is 5806.81kN, equal to the reported End force at bottom left.
•	End force includes tension and shear forces. The square root of the sum of squares of the three components at top left is also 5806.81kN.
End Force includes tension and shear forces, whereas Effective tension reports tension only. This distinction explains the apparent discrepancy.

The Statics settings on the General data form differ substantially from the defaults. Although the custom settings may have a specific basis, the reviewed run solved statics quickly without apparent problems using the defaults.
 
![alt text](image.png)
Further model-specific assistance requires the relevant model and result details.
Best wishes,
<vendor support engineer>

 
T :  +44(0)1229 584742
E :  [email removed]
W:  www.orcina.com
 


________________________________________
From: Vamsee Achanta [email removed]
Sent: [date removed]
To: Orcina [email removed]
Cc: <client engineer> [email removed]; [email removed] [email removed]; <client engineer> [email removed]
Subject: RE: Vessel Loads | In Vessel Coordinate System 
 
<vendor support engineer>,
 
Thank you for the prompt response. Please find attached the .dat file. The time  is : 6918.25s
 
The line is: Strut2_Body,  End B
The attached Vessel is: FST2
 
The detailed results are below. Their minima and maxima appear to occur at approximately the same time.
 
Thank you,
Vamsee
 
 
From: Orcina [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Cc: <client engineer> [email removed]; [email removed]; <client engineer> [email removed]
Subject: Re: Vessel Loads | In Vessel Coordinate System
 
Dear Vamsee,
 
Specific advice requires the .dat file and the simulation time associated with the results below.
 
Best wishes,
<vendor support engineer>
 
 
 
 
T :  +44(0)1229 584742
E :  [email removed]
W:  www.orcina.com
 
________________________________________
From: Vamsee Achanta [email removed]
Sent: [date removed]
To: Orcina [email removed]
Cc: <client engineer> [email removed]; [email removed] [email removed]; <client engineer> [email removed]
Subject: RE: Vessel Loads | In Vessel Coordinate System
 
Dear <vendor support engineer>,
 
End Lx, Ly and Lz forces and End B tension are being extracted at the same end. Their values at the same time do not appear to match; details follow.
 
Tension at End B: 5966.4 kN
Moment: 0
Bend Restrictor Load (For bend restrictor design if needed): 11851 kN
 
End Lx, Ly, Lz (at end B). Moments are also zero
 
Strut6_FST_Lx	Strut6_FST_Ly	Strut6_FST_Lz
kN	kN	kN
-2271.3	5361.7	1560.3
 
Resultant of end components: 6028.38 kN
 
Why is there a difference between line tension and Resultant? Any insight will be greatly appreciated.
 
Thank you,
Vamsee
 
From: Orcina [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Cc: <client engineer> [email removed]; [email removed]
Subject: Re: Vessel Loads | In Vessel Coordinate System
 
Dear Vamsee,
 
Thank you for your question about reporting loads with respect to the vessel's coordinate system.
 
The question requires clarification. The following general guidance applies; further model-specific advice requires a copy of the model and a more detailed question.
 
OrcaFlex generates end-load results, including forces and moments, in selectable axes: global, local or line-end axes, as described on the help page:
 
 
 
For a strut, selecting local line-end axes (L_xyz) is expected to give the requested vessel-axis results if the interpretation of the question is correct. Alternatively, zero-mass constraints or 6D buoys attached to the vessel can provide connection points for result extraction. Further guidance requires confirmation of the required axes.
 
If the required result is still unclear, a copy of the model is needed for further assessment.
 
Best wishes,
<vendor support engineer>
 
 
T :  +44(0)1229 584742
E :  [email removed]
W:  www.orcina.com
 
 
 
________________________________________
From: Vamsee Achanta [email removed]
Sent: [date removed]
To: Orcina [email removed]
Cc: <client engineer> [email removed]; [email removed] [email removed]
Subject: Vessel Loads | In Vessel Coordinate System
 
Dear Support Representative,
 
An articulated strut is attached to a ship, as shown in the schematic below.
 
Strut loads on the ship are available in global coordinates. Can those loads also be extracted in ship coordinates, and which documentation describes the procedure?
 
 
 
 
Thank you,
Vamsee
