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
import numpy as np
angle= 30 
ang=np.pi*angle/180.
matr=np.array([[np.cos(ang), -np.sin(ang)],[np.sin(ang), np.cos(ang)]])
pt3=np.array([200,-50])
pt4=np.array([200,50])
pt1=np.array([-200,-50])
pt2=np.array([-200,50])

tourne1=matr.dot(pt1)
tourne2=matr.dot(pt2)
tourne3=matr.dot(pt3)
tourne4=matr.dot(pt4)

geompy = geomBuilder.New()

O = geompy.MakeVertex(0, 0, 0)
OX = geompy.MakeVectorDXDYDZ(1, 0, 0)
OY = geompy.MakeVectorDXDYDZ(0, 1, 0)
OZ = geompy.MakeVectorDXDYDZ(0, 0, 1)
geomObj_1 = geompy.MakeVertex(tourne1[0], tourne1[1]+200, 0)
geomObj_2 = geompy.MakeVertex(tourne2[0], tourne2[1]+200, 0)
geomObj_3 = geompy.MakeVertex(tourne3[0], tourne3[1]+200, 0)
geomObj_4 = geompy.MakeVertex(tourne4[0], tourne4[1]+200, 0)
geomObj_5 = geompy.MakeLineTwoPnt(geomObj_4, geomObj_3)
geomObj_6 = geompy.MakeLineTwoPnt(geomObj_3, geomObj_1)
geomObj_7 = geompy.MakeLineTwoPnt(geomObj_1, geomObj_2)
geomObj_8 = geompy.MakeLineTwoPnt(geomObj_2, geomObj_4)
Face_1 = geompy.MakeFaceWires([geomObj_5, geomObj_6, geomObj_7, geomObj_8], 1)
[Wire_1] = geompy.ExtractShapes(Face_1, geompy.ShapeType["WIRE"], True)
[Edge_1,Edge_2,Edge_3,Edge_4] = geompy.ExtractShapes(Wire_1, geompy.ShapeType["EDGE"], True)
[Wire_1] = geompy.GetExistingSubObjects(Face_1, False)
[Wire_1] = geompy.GetExistingSubObjects(Face_1, False)
[Wire_1] = geompy.GetExistingSubObjects(Face_1, False)
[Wire_1] = geompy.GetExistingSubObjects(Face_1, False)
Group_1 = geompy.CreateGroup(Edge_1, geompy.ShapeType["EDGE"])
geompy.UnionIDs(Group_1, [1])
Group_2 = geompy.CreateGroup(Edge_2, geompy.ShapeType["EDGE"])
geompy.UnionIDs(Group_2, [1])
Group_3 = geompy.CreateGroup(Edge_3, geompy.ShapeType["EDGE"])
geompy.UnionIDs(Group_3, [1])
Group_4 = geompy.CreateGroup(Edge_4, geompy.ShapeType["EDGE"])
geompy.UnionIDs(Group_4, [1])
geompy.addToStudy( O, 'O' )
geompy.addToStudy( OX, 'OX' )
geompy.addToStudy( OY, 'OY' )
geompy.addToStudy( OZ, 'OZ' )
geompy.addToStudy( Face_1, 'Face_1' )
geompy.addToStudyInFather( Face_1, Wire_1, 'Wire_1' )
geompy.addToStudyInFather( Wire_1, Edge_1, 'Edge_1' )
geompy.addToStudyInFather( Wire_1, Edge_2, 'Edge_2' )
geompy.addToStudyInFather( Wire_1, Edge_3, 'Edge_3' )
geompy.addToStudyInFather( Wire_1, Edge_4, 'Edge_4' )
geompy.addToStudyInFather( Edge_1, Group_1, 'Group_1' )
geompy.addToStudyInFather( Edge_2, Group_2, 'Group_2' )
geompy.addToStudyInFather( Edge_3, Group_3, 'Group_3' )
geompy.addToStudyInFather( Edge_4, Group_4, 'Group_4' )

###
### SMESH component
###

import  SMESH, SALOMEDS
from salome.smesh import smeshBuilder

smesh = smeshBuilder.New()
#smesh.SetEnablePublish( False ) # Set to False to avoid publish in study if not needed or in some particular situations:
                                 # multiples meshes built in parallel, complex and numerous mesh edition (performance)

LocalLength_1 = smesh.CreateHypothesis('LocalLength')
LocalLength_1.SetLength( 10 )
LocalLength_1.SetPrecision( 1e-07 )
Mesh_1 = smesh.Mesh(Face_1)
NETGEN_1D_2D = Mesh_1.Triangle(algo=smeshBuilder.NETGEN_1D2D)
NETGEN_2D_Simple_Parameters_1 = NETGEN_1D_2D.Parameters(smeshBuilder.SIMPLE)
NETGEN_2D_Simple_Parameters_1.SetLocalLength( 5 )
NETGEN_2D_Simple_Parameters_1.LengthFromEdges()
NETGEN_2D_Simple_Parameters_1.SetAllowQuadrangles( 0 )
isDone = Mesh_1.Compute()
Edge_1_1 = Mesh_1.GroupOnGeom(Edge_1,'Edge_1',SMESH.EDGE)
Edge_2_1 = Mesh_1.GroupOnGeom(Edge_2,'Edge_2',SMESH.EDGE)
Edge_3_1 = Mesh_1.GroupOnGeom(Edge_3,'Edge_3',SMESH.EDGE)
Edge_4_1 = Mesh_1.GroupOnGeom(Edge_4,'Edge_4',SMESH.EDGE)
smesh.SetName(Mesh_1, 'Mesh_1')
try:
  Mesh_1.ExportMED(r'/home/D14448/trapeze.med',auto_groups=0,minor=41,overwrite=1,meshPart=None,autoDimension=1)
  pass
except:
  print('ExportMED() failed. Invalid file name?')
Mesh_1.Reorient2D(Mesh_1,[ 1, 0, 0 ],[ 0, 0, 0 ])
Mesh_1.Reorient2D(Mesh_1,[ 0, 0, 1 ],[ 0, 0, 0 ])


## Set names of Mesh objects
smesh.SetName(NETGEN_1D_2D.GetAlgorithm(), 'NETGEN 1D-2D')
smesh.SetName(NETGEN_2D_Simple_Parameters_1, 'NETGEN 2D Simple Parameters_1')
smesh.SetName(LocalLength_1, 'LocalLength_1')
smesh.SetName(Mesh_1.GetMesh(), 'Mesh_1')
smesh.SetName(Edge_1_1, 'Edge_1')
smesh.SetName(Edge_3_1, 'Edge_3')
smesh.SetName(Edge_2_1, 'Edge_2')
smesh.SetName(Edge_4_1, 'Edge_4')


if salome.sg.hasDesktop():
  salome.sg.updateObjBrowser()
