# Line types: Contact data

> Source: Orcina WebHelp (https://www.orcina.com/webhelp/)

## Outer contact diameter

Contact between lines and the [seabed](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Environment,Seabeddata.htm), [elastic solids](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes.htm#ShapesElasticSolids) or [clashing with other lines](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linetheory,Clashing.htm) takes full account of the diameter of the line: this value gives the diameter to be used in these contact calculations. If the value is '~', then the value given for the line [outer diameter](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linetypes,Geometry,massexpansiondata.htm) is used.

Contact diameter is also used in the calculation of [line contact clearance](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Lineresults,Contact.htm) results and as the drawing diameter for [shaded graphics](https://www.orcina.com/webhelp/OrcaFlex/Content/html/3Dviews.htm#GraphicsMode) views.

|  |  |
| --- | --- |
| Note: | For contact between lines and the seabed or elastic solids, contact is modelled between a node and the contact surface. For a node at a line section boundary, we choose the contact diameter to be the *larger* of the contact diameters of the line types either side of the node. For line-to-line contact, the contact is between pairs of segments: since each segment has a single well-defined line type, there is no ambiguity over contact diameter. |

## Inner contact diameter

The [inside](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linecontact,Modelling.htm) or [around](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linecontact,Modelling.htm) types of [line contact](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linecontact,Modelling.htm) both represent the placement of one line *within* another. For this contact model, an inner contact diameter is therefore required to describe the bore of the outermost line in the contact relationship. If the value is '~', then the value given for the line [inner diameter](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linetypes,Geometry,massexpansiondata.htm) is used.

At a line section boundary, for a node of the [penetrating](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linecontact,Data.htm) line in a line contact relationship, we choose the inner contact diameter to be the smaller of the contact diameters of the line types either side of the node.

|  |  |
| --- | --- |
| Note: | Although the contact diameters cannot be directly specified for [homogeneous pipe](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linetypes,Data.htm) category line types, both the inner and outer contact diameter presented for these line types will account for any [coatings or linings](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linetypes,Coatingsliningsdata.htm) applied to the homogeneous pipe line type. |

## Clash stiffness and clash damping

The stiffness and damping values used by the [clashing algorithm](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Linetheory,Clashing.htm). Damping is only included when using the [explicit integration scheme](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Generaldata,Dynamics.htm).
