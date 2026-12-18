Hello Vamsee,

The vendor website provides pipelay examples exploring different stinger representations. The correspondence also supplied a model and links illustrating other relevant features:
<https://www.orcina.com/resources/examples/?key=e>

? Pipeline spanning (lay to rough seabed).dat
o Simple pipelay operation onto a 2D profiled seabed. This could be developed further to use a 3D seabed described by a list of seabed coordinates. You could use this kind of model as the basis for in place pipeline analysis, carrying the seabed friction properties through with a restart analysis.
? For modelling interaction between the pipeline and the seabed in the tangential plane, one option is to apply the regular OrcaFlex friction model. Alternatively, if you want to model something more complex, such as modelling breakout from a berm, you can assign lateral and axial resistance profiles. This feature was introduced in v11.2 and you can find more information on this subject by watching the following user group meeting video (<https://www.youtube.com/watch?v=-p4RO4hMt7I&t=265s>).
? Version 11.3 introduced tabular line contents. Combined with expansion tables, this feature can model pipeline buckling caused by changes in contents temperature. The following video describes it (<https://www.youtube.com/watch?v=HlCJHK1Flx8&t=240s>).
? Seabed-normal reaction is typically modelled with global seabed stiffness. Pipeline analysis may require stiffness to vary along the pipeline; version 11.4 introduced this capability. The following video describes the changes (<https://www.youtube.com/watch?v=eNEez6rL-yA&t=264s>).
? At the time of the correspondence, version 11.5 was planned for release towards year-end, with cover models for loads on buried lines intended to support upheaval-buckling modelling.

The examples address the pipeline-modelling features discussed above.

Kind regards,
<vendor support engineer>
=======================

From: Vamsee Achanta [email removed]
Sent: [date removed]
To: Orcina [email removed]
Subject: OrcaFlex | Pipeline Analysis Capabilities

Dear Support Representative,

Do you have an example of pipeline installation analysis i.e. laydown pipe and assess the free-spans similar what happens in SAGE or similar software?

Mainly interested in knowing the extend or capabilities of the OrcaFlex for pipeline basic analysis that is usually dealt in ABAQUS or MATHCAD i.e. free-span, lateral buckling, global buckling etc.

Thank you,
Vamsee
