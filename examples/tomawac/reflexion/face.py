#!/usr/bin/env python

###
### This file is generated automatically by SALOME v9.5.0 with dump python functionality
###

import sys
import salome

salome.salome_init()
import salome_notebook
notebook = salome_notebook.NoteBook()
sys.path.insert(0, r'/home/D14448/telemac/examples/tomawac/reflexion')

###
### GEOM component
###

import GEOM
from salome.geom import geomBuilder
import math
import SALOMEDS


geompy = geomBuilder.New()

O = geompy.MakeVertex(0, 0, 0)
OX = geompy.MakeVectorDXDYDZ(1, 0, 0)
OY = geompy.MakeVectorDXDYDZ(0, 1, 0)
OZ = geompy.MakeVectorDXDYDZ(0, 0, 1)
Vertex_1 = geompy.MakeVertex(0, 0, 0)
Vertex_2 = geompy.MakeVertex(50, 0, 0)
Vertex_3 = geompy.MakeVertex(0, 100, 0)
Vertex_4 = geompy.MakeVertex(25, 100, 0)
Line_1 = geompy.MakeLineTwoPnt(Vertex_4, Vertex_3)
Line_2 = geompy.MakeLineTwoPnt(Vertex_3, Vertex_1)
Line_3 = geompy.MakeLineTwoPnt(Vertex_1, Vertex_2)
Line_4 = geompy.MakeLineTwoPnt(Vertex_2, Vertex_4)
Face_1 = geompy.MakeFaceWires([Line_1, Line_2, Line_3, Line_4], 1)
geomObj_1 = geompy.GetInPlace(Face_1, Line_1, True)
[geomObj_2,geomObj_3] = geompy.SubShapeAll(geomObj_1, geompy.ShapeType["VERTEX"])
geomObj_4 = geompy.GetInPlace(Face_1, Line_1, True)
[geomObj_5,geomObj_6] = geompy.SubShapeAll(geomObj_4, geompy.ShapeType["VERTEX"])
Group_1 = geompy.CreateGroup(Face_1, geompy.ShapeType["EDGE"])
geompy.UnionIDs(Group_1, [3, 6, 8, 10])
Group_2 = geompy.CreateGroup(Face_1, geompy.ShapeType["EDGE"])
geompy.UnionIDs(Group_2, [3, 6, 8, 10])
Group_3 = geompy.CreateGroup(Face_1, geompy.ShapeType["EDGE"])
geompy.UnionIDs(Group_3, [3, 6, 8, 10])
Group_4 = geompy.CreateGroup(Face_1, geompy.ShapeType["EDGE"])
geompy.UnionIDs(Group_4, [3, 6, 8, 10])
[geomObj_1, geomObj_4, Group_1, Group_2, Group_3, Group_4] = geompy.GetExistingSubObjects(Face_1, False)
geompy.addToStudy( O, 'O' )
geompy.addToStudy( OX, 'OX' )
geompy.addToStudy( OY, 'OY' )
geompy.addToStudy( OZ, 'OZ' )
geompy.addToStudy( Vertex_1, 'Vertex_1' )
geompy.addToStudy( Vertex_2, 'Vertex_2' )
geompy.addToStudy( Vertex_3, 'Vertex_3' )
geompy.addToStudy( Vertex_4, 'Vertex_4' )
geompy.addToStudy( Line_1, 'Line_1' )
geompy.addToStudy( Line_2, 'Line_2' )
geompy.addToStudy( Line_3, 'Line_3' )
geompy.addToStudy( Line_4, 'Line_4' )
geompy.addToStudy( Face_1, 'Face_1' )
geompy.addToStudyInFather( Face_1, Group_1, 'Group_1' )
geompy.addToStudyInFather( Face_1, Group_2, 'Group_2' )
geompy.addToStudyInFather( Face_1, Group_3, 'Group_3' )
geompy.addToStudyInFather( Face_1, Group_4, 'Group_4' )

###
### SMESH component
###

import  SMESH, SALOMEDS
from salome.smesh import smeshBuilder

smesh = smeshBuilder.New()
#smesh.SetEnablePublish( False ) # Set to False to avoid publish in study if not needed or in some particular situations:
                                 # multiples meshes built in parallel, complex and numerous mesh edition (performance)

Mesh_1 = smesh.Mesh(Face_1)
MG_CADSurf = Mesh_1.Triangle(algo=smeshBuilder.MG_CADSurf)
#Group_1_1 = Mesh_1.GroupOnGeom(__NOT__Published__Object__,'',SMESH.EDGE)
#Group_2_1 = Mesh_1.GroupOnGeom(__NOT__Published__Object__,'',SMESH.EDGE)
Group_1_2 = Mesh_1.GroupOnGeom(Group_1,'Group_1',SMESH.EDGE)
Group_2_2 = Mesh_1.GroupOnGeom(Group_2,'Group_2',SMESH.EDGE)
Group_3_1 = Mesh_1.GroupOnGeom(Group_3,'Group_3',SMESH.EDGE)
Group_4_1 = Mesh_1.GroupOnGeom(Group_4,'Group_4',SMESH.EDGE)
isDone = Mesh_1.Compute()
[ Group_1_1, Group_2_1, Group_1_2, Group_2_2, Group_3_1, Group_4_1 ] = Mesh_1.GetGroups()


## Set names of Mesh objects
smesh.SetName(MG_CADSurf.GetAlgorithm(), 'MG-CADSurf')
smesh.SetName(Mesh_1.GetMesh(), 'Mesh_1')
smesh.SetName(Group_1_1, 'Group_1')
smesh.SetName(Group_1_2, 'Group_1')
smesh.SetName(Group_2_1, 'Group_2')
smesh.SetName(Group_3_1, 'Group_3')
smesh.SetName(Group_2_2, 'Group_2')
smesh.SetName(Group_4_1, 'Group_4')


if salome.sg.hasDesktop():
  salome.sg.updateObjBrowser()
