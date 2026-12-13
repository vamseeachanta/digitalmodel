

From: Orcina [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Cc: <client engineer> [email removed]; [email removed]
Subject: RE: OrcaFlex | Startup Scripts

Dear Vamsee,

The default number of cores can be set using a registry entry, so there is no need for a startup script.

The illustrated configuration uses 12 of 16 total cores:

Windows Registry Editor Version 5.00

[HKEY_LOCAL_MACHINE\SOFTWARE\WOW6432Node\Orcina\OrcaFlex]
"DefaultThreadCount"=dword:0000000c

Other startup settings may be configurable through a similar approach; specific requirements need further assessment.

Regards,

<vendor support engineer>.

T :  +44(0)1229 584742
E :  [email removed]
W:  <www.orcina.com>

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: Orcina [email removed]
Cc: <client engineer> [email removed]; [email removed]
Subject: OrcaFlex | Startup Scripts

Dear Support Representative,

Is there a way to run a start-up python scripts on the OrcaFlex opening to set some simple initial settings?

For example, the intended thread count is 0.9 times the maximum available cores to retain system responsiveness.

Thank you,
Vamsee
