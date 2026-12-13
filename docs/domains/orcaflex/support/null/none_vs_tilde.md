**RE: YML FIles | Tilde or null or None**

====================

Dear Vamsee,

The YAML-processing setup includes:

import yaml

def represent_none(self,_):
    return self.represent_scalar('tag:yaml.org,2002:null', '~')

yaml.add_representer(type(None), represent_none)
in the topmatter, before YAML files are loaded and emitted for OrcaFlex.

This setup may address the issue. Otherwise, diagnosis requires a minimal runnable program and OrcaFlex YAML files that reproduce it.

Regards,

<vendor support engineer>.

====================

a contractor Classification - General Use
From: <name> <email>
Sent: [date removed]
To: Orcina <email>
Subject: YML FIles | Tilde or null or None

Tilde and null do not appear interchangeable in the YAML files. The tilde is being injected as a single-quoted string. Why does this produce different behaviour?

Thank you,
Vamsee
