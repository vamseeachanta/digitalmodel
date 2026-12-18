# Shapes: Data

> Source: Orcina WebHelp (https://www.orcina.com/webhelp/)

## Data common to all shapes

### Name

Used to refer to the [shape](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes.htm).

### Type

One of [elastic solid](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes.htm#ShapesElasticSolids), [trapped water](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes.htm#ShapesTrappedWater), [drawing](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes.htm), [wire frame](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes.htm) or [label](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes.htm).

### Shape

One of [block](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Blocks.htm), [cylinder](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Cylinders.htm), [curved plate](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Curvedplates.htm) or [plane](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Planes.htm).

### Connection

A shape can be **fixed**, **anchored** or [connected to another object](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Objectconnections.htm).

### Position

Each shape has position and orientation data. The position is always that of the origin of the shape's local axes. For [blocks](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Blocks.htm), [wire frame shapes](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Wireframe.htm) and [label shapes](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Labels.htm) it is named **origin**; for [cylinders](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Cylinders.htm) and [curved plates](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Curvedplates.htm) it is named **end position**; and for [planes](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Planes.htm) it is named **point on plane**. In all cases, the position is specified by $x$, $y$ and $z$ [connection coordinates](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Objectconnections.htm#ConnectionCoordinates). The nature of the orientation data differs between different shapes; these data are described separately for each shape.

## Further data

Each **shape** has further data specific to that shape, described under the corresponding topic: see [blocks](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Blocks.htm), [cylinders](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Cylinders.htm), [curved plates](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Curvedplates.htm), [planes](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Planes.htm), [wire frame shapes](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Wireframe.htm) and [label shapes](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes,Labels.htm).

## Data for elastic solids

The [elastic solid](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapes.htm#ShapesElasticSolids)  **type** (independent of **shape**) has additional data for its stiffness and damping properties which do not apply to any other type. They are not intended for detailed modelling of inter-object contact, so the precise values given are not usually important: it is more important that the overall behaviour of the interaction is reasonable. Their stiffness should, then, be sufficiently large to keep penetration small, but not so large as to introduce very short natural periods which in turn require very short simulation time steps.

### Normal stiffness

Can be either linear or nonlinear. To specify a linear stiffness, enter a single stiffness value that is the reaction force that the solid applies per unit depth of penetration per unit area of contact. For nonlinear stiffness, use [variable data](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Variabledata.htm) to specify a table of reaction force per unit area of contact against depth of penetration.

### Shear stiffness

The **shear stiffness** is used by the [friction calculation](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Frictiontheory.htm). A value of 0 disables friction. A value of ~ tells OrcaFlex to use the normal stiffness value: if the normal stiffness is nonlinear, then the normal stiffness corresponding to zero penetration is used.

### Damping

The [percentage of critical damping](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Shapetheory.htm) for the elastic solid. Damping is only included when using the [explicit integration scheme](https://www.orcina.com/webhelp/OrcaFlex/Content/html/Generaldata,Dynamics.htm).
