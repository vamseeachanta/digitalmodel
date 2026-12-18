## Summary


https://realpython.com/python-yaml/

Possible solution is to use a LoaderClass (BaseLoader) to identify the main keys.

ASCII encoding may need to be considered when reading the file.


The YAML utilities need to follow current PyYAML practices; see the link above.


## Communications

Vamsee

The cause of the issue was not established from the single supplied code line. Diagnosis requires a minimal, complete program that reproduces the issue.

But based on the error message it seems likely that ymlfile is a closed file.

Your YAML file is 36MB in size. Trying to load that with pyyaml is going to be a performance challenge. That's because pyyaml will do this by creating a Python dictionary that contains the entire structure. That's going to be very expensive for this type and size of data.

OrcaFlex loads the supplied YAML in around 45s using an event-based parser that constructs the model from structured-YAML events. The Python investigation instead used a simpler model.

A model containing one default vessel was created and loaded as follows:

import yaml
doc = yaml.safe_load(open("test.yml", "r", encoding="utf-8-sig"))

The files contain a UTF-8 BOM. The encoding needs to convey this to the Python libraries so the BOM is not treated as document content.

The YAML file eventually loads, but slowly. Variation files may reduce this overhead if static data can be separated from changing data. The suggested static subset was the large 3D seabed and vessel-type properties, while positions and model configurations were expected to change; this partition requires confirmation for the application.

The proposed arrangement stores 3D seabed and vessel-type data in a binary .dat base model and the remaining data in a variation YAML file. The original model was reported to load in around five minutes; separating the static data was expected to improve the workflow.

At the time of the correspondence, support for specifying 3D seabed data in an external text file was under development for the next release, intended to improve efficiency for large data sets.

Best regards,

<vendor support engineer>

From: Vamsee Achanta [email removed] 
Sent: [date removed]
To: Orcina [email removed]
Subject: YML File | Read Using Python

Dear Support Representative,

What is the preferred way to read a YAML file exported by OrcaFlex? Loading it in Python produced the error below.

Code : Using pyyaml
yaml.safe_load(ymlfile)

Error:
data = self.stream.read(size) ^^^^^^^^^^^^^^^^^^^^^^ ValueError: I/O operation on closed file.

Thank you,
