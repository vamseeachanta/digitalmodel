Hi Vamsee,

Your understanding of OrcaWave is correct. It is a diffraction program used to calculate loading and response for wet bodies due to surface water waves.

OrcaWave can be used to provide OrcaFlex with vessel type data such load RAOs, displacement RAOs, added mass and damping, mean drift loads and full QTFs. If you want to model other effects such as wind loading, current loading or additional damping, the user must provide the coefficients.

Kind regards,
<vendor support engineer>

T :  +44(0)1229 584742
E :  [email removed]
W:  <www.orcina.com>

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: Orcina [email removed]
Cc: <client engineer> [email removed]
Subject: RE: OrcaWave | Multibody Analysis

<vendor support engineer>,

A friendly follow-up to close out this support question.

OrcaWave is only for diffraction analysis and can only handle variations in wave fields around bodies. Not current flow fields.
OrcaFlex uses OrcaWave output and user-supplied drag coefficients. The drag-coefficient basis is the user’s responsibility.

Confirmation of this interpretation was requested.

Thank you,
Vamsee

From: <client engineer> [email removed]
Sent: [date removed]
To: Orcina [email removed]; Vamsee Achanta [email removed]
Subject: RE: OrcaWave | Multibody Analysis

<vendor support engineer>,

The final sentence required clarification.
Can OrcaFlex use predefined current coefficients over an array of relative headings to analyse system response to current?
Does the limitation concern determining the coefficients themselves? Confirmation was requested.

Thanks,
<client engineer>

From: Orcina [email removed]
Sent: [date removed]
To: Vamsee Achanta [email removed]
Cc: <client engineer> [email removed]
Subject: RE: OrcaWave | Multibody Analysis

Dear Vamsee,

OrcaWave can perform multibody diffraction analysis, in which each body is influenced by the others through wave diffraction and radiation. Vendor example L03 illustrates a semi-submersible divided into several bodies; the same approach can also apply to independent floating objects.

When you run a multibody diffraction analysis, you should expect to report extended added mass and damping matrices which capture the impact that oscillation of one body has on another member of the group. Furthermore there is potential for significant change to the load RAOs and displacement RAOs as well as the QTFs if you choose to calculate them.

OrcaWave/OrcaFlex are not capable of calculating fluid loading coefficients for bodies in a flow field. Instead, OrcaFlex is typically used take that loading coefficients and analyse the system response when subjected to various environmental load cases.

Kind regards,
<vendor support engineer>

T :  +44(0)1229 584742
E :  [email removed]
W:  <www.orcina.com>

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: Orcina [email removed]
Cc: <client engineer> [email removed]
Subject: OrcaWave | Multibody Analysis

Dear Support Representative,

Can multibody diffraction analysis represent bodies close enough to influence the flow field around one another? The intended analysis is outlined below:
a/ Hydrodynamic data (i.e. RAOs, QTFs etc.) for each body taking the flow-field effect (as compared to free floating body) into account?
b/ This is a far shot which is the scope of CFD software but worth asking anyway. Is there a provision to get current coefficients/forces on each body taking the flow-field effect into account?

Is there an example that covers any of the above example(s) or scenarios?

Thank you very much,
Vamsee

Orcina Ltd., Daltongate, Ulverston, Cumbria LA12 7AJ, UK. Company no. 1996191, registered in England & Wales.
