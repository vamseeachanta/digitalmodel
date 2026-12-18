## Introduction

Process to define external force

## External Force

Node position, velocity etc. in X and Y Direction
Calculate the forces in X and Y (Using script)
Apply back to the node (Using script)

- Run using a regular wave input to the ship
  - Check results (i.e. X,Y force on the mooring via X,Y velocity of the node)

External Force Example

### Develop Code

- Utilize virtual environment to test the python code
- Test the code with another function.
- Wireup AQWA node/variables to the forces

### Digital Model - Error Troubleshooting

Ensure the more than zero files are found by the program.

<code>
Exception ignored in: <function AqwaServerMgr.__del__ at 0x00000198EE4FD1C0>
Traceback (most recent call last):
  File "K:\python\digitalmodel\src\digitalmodel\custom\aqwa\ef_server\AqwaServerMgr.py", line 196, in __del__
    self.Connection.shutdown(socket.SHUT_RDWR)
</code>

### Way Forward

- Create a Python3 server (more flexibility). But many things have to be changed.
  - The initial assumption was that AqwaServerMgr required a Python 2 server. Does Python 3 require a separate virtual environment or server? This assumption requires confirmation.

-

### Python 3 vs. Python 2

Python Interpreter Versions

| ANSYS Version | CPython Version | Notes |
| --- | --- | --- |
| 2024 R1 | 3.8.5 | |
| 2022 R2 | 3.7 | |
| 18.1 | 2.7 | |

### Reference - Python 3 vs. Python 2

<vendor support engineer>,

The driving example files were unchanged between versions, which led to an assumption that the interpreter was still old. The newer versions use a Python 3 interpreter. A run in the 2022 version was planned.

You can close this ticket for now.

Thank you,
Vamsee

From: <vendor support engineer> [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Subject: RE: ANSYS AQWA | External Force Calculation Python2 vs. Python 3

Well, you are running an old version of the software. ?? R18.1 is considered old at this point? not quite ancient but getting there. ??

<vendor support engineer>
DRD Technology
Technical Support: 918.743.3013 x 1
Office: [direct line removed]

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: <vendor support engineer> [email removed]
Subject: RE: ANSYS AQWA | External Force Calculation Python2 vs. Python 3

The print statements in AqwaServerMgr.py prompted the interpreter question. A trial run was planned.

Python 3 was the preferred programming language because its syntax was familiar and Python 2 support had ended.

Vamsee

From: <vendor support engineer> [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Subject: RE: ANSYS AQWA | External Force Calculation Python2 vs. Python 3

Vamsee,

Python 3 can be used. The basis for classifying AqwaServerMgr.py as Python 2 was unclear. A separate Python installation can be selected for the external force module, per the documentation:

<https://ansyshelp.ansys.com/account/Secured?returnurl=/Views/Secured/corp/v241/en/aqwa_ref/aqwaref_ext_forces_server_pythonmod.html>

The bundled Python installation is recommended unless its functionality does not meet the application requirements.

<vendor support engineer>
DRD Technology
Technical Support: 918.743.3013 x 1
Office: [direct line removed]

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: support [email removed]
Subject: ANSYS AQWA | External Force Calculation Python2 vs. Python 3

Dear Support Representative,

The External Force calculation module supplied in AQWA Utils is being used.

C:\Program Files\ANSYS Inc\v181\aqwa\utils\ExternalForceCalculation

Can the module use Python 3? The following assumptions require confirmation before further code development:

a/ The initial assumption was that AqwaServerMgr.py required a Python 2 server.
b/ A second assumption was that Python 3 would require a separate virtual environment or server. Confirmation was requested.

Thank you,
Vamsee
