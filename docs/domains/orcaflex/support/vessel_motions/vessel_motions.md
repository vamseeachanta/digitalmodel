Vamsee

OrcaFlex already does the rigid body transformations that you need, both from the GUI and from the API.

From the GUI, when you select a motion result (position, velocity, acceleration) you are also asked for a results reporting position, relative to the body origin, and with respect to body axes. For example:

 ![alt text](image.png)

This is documented here: https://www.orcina.com/webhelp/OrcaFlex/Redirector.htm?Results,Producingresults.htm

The API supplies this information through the objectExtra parameter of result functions. An example is provided in the object-extra section of An introduction to the Python interface to OrcaFlex.

Best regards,

<vendor support engineer>

From: Vamsee Achanta [email removed] 
Sent: [date removed]
To: Orcina [email removed]
Subject: OrcaFlex | 6DOF Transformation

Dear Support Representative,

For a vessel time-domain analysis, which function or command returns six-degree-of-freedom motions, velocities, accelerations and statistics at an arbitrary location? The locations were not specified before the analysis and need to be evaluated afterwards. The intended function form follows:
motions_at_location = OrcFXAPI.function  (Vessel Object, Location (X, Y, Z)) 
velocity_at_location = OrcFXAPI.function  (Vessel Object, Location (X, Y, Z)) 
acceleration_at_location = OrcFXAPI.function  (Vessel Object, Location (X, Y, Z)) 

Worst case, if you know of an industry standard rigid body motion python function, please let me know?

Thank you,
Vamsee


