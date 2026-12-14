**RE: Setting Line Orientations**

====================

Hi,

If you already know the azimuth and declination of the line at the two ends relative to the global reference frame, your goal is to report those angles about a new axis system, that of the two vessel objects to which the line will be connected.

The easiest way to accomplish this is to fix the lines to the global frame, input the azimuth and declination angles accordingly, then update the line connection status so that endA is connected to the host and endB to the installation vessel. You can do this via the API and the line end azimuth and declination angles will be updated automatically so that they are quoted in the vessel local axis system.

Euler rotation matrices are recommended for implementing the transformation directly.

Kind regards,
<vendor support engineer>
====================

**[date removed]**

The model contains a host vessel and an installation vessel, with an angle between them defined relative to global directions.

The global azimuth and declination are known. Which formula defines line-end orientations without using the OrcaFlex GUI, and which knowledge article describes it?

Example data:
Host: 0  0             -9.46      0             -0.21      0
Installation vessel: 100   150        0             0             0             26

Line orientations: the target declination is 5 degrees from vertical at the host vessel and 0 degrees from vertical at the installation vessel.

Thank you,
Vamsee
