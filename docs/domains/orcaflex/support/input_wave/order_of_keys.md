Vamsee

Tz and Tp are interdependent. Although both are exposed as user-settable variables, changing either updates the other. The relationship can be inspected in the GUI.

The way that Tz and Tp are related depends on the form of the spectrum. And you are also modifying gamma, the peak enhancement factor, which affects the form of the spectrum. Note that when you modify gamma in the GUI, Tz remains unchanged, but Tp is updated.

The documentation (https://www.orcina.com/webhelp/OrcaFlex/Redirector.htm?Environment,DataforJONSWAPandISSCspectra.htm) does cover this. The key text is:

With partially specified parameters, assignment order matters. The relationship between Tz and Tp (or fm) depends on the spectral parameter shown as ? in the source text. Changing that parameter updates Tp and fm while keeping Tz constant, so it must be set before either Tp or fm.

Based on this you should change your YAML to set gamma before Tp, like so:

    Wave1:
      WaveDirection: 75.00
      WaveHs: 1.69
      WaveGamma: 3.00
      WaveTp: 4.84


Best regards,

<vendor support engineer>

From: Vamsee Achanta [email removed] 
Sent: [date removed]
To: Orcina [email removed]
Cc: <client engineer> [email removed]
Subject: OrcaFlex | Tp | not reading accurately?

Dear Support Representative,

The attached input was used; an excerpt follows. Why is Tp read as approximately 4.45s? Spot checks indicated an expected Tp of 1s.

Input:
    Wave1:
      WaveDirection: 75.00
      WaveHs: 1.69
      WaveTp: 4.84
      WaveGamma: 3.00

For some reason, the program reads this input as given below in the UI i.e. Tp = 4.45s. 

![alt text](image.png)

Thank you,
Vamsee
