#!/usr/bin/env python

###
### This file is generated automatically by SALOME v9.5.0 with dump python functionality
###

import sys
import salome

salome.salome_init()
import salome_notebook
notebook = salome_notebook.NoteBook()
sys.path.insert(0, r'/home/D14448')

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
Face_1 = geompy.MakeFaceHW(400, 100, 1)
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

Mesh_1 = smesh.Mesh(Face_1)
MG_CADSurf = Mesh_1.Triangle(algo=smeshBuilder.MG_CADSurf)
MG_CADSurf_Parameters_1 = MG_CADSurf.Parameters()
MG_CADSurf_Parameters_1.SetPhySize( 5 )
MG_CADSurf_Parameters_1.SetMinSize( 5 )
MG_CADSurf_Parameters_1.SetMaxSize( 5 )
MG_CADSurf_Parameters_1.SetChordalError( 5 )
isDone = Mesh_1.Compute()
Edge_1_1 = Mesh_1.GroupOnGeom(Edge_1,'Edge_1',SMESH.EDGE)
Edge_2_1 = Mesh_1.GroupOnGeom(Edge_2,'Edge_2',SMESH.EDGE)
Edge_3_1 = Mesh_1.GroupOnGeom(Edge_3,'Edge_3',SMESH.EDGE)
Edge_4_1 = Mesh_1.GroupOnGeom(Edge_4,'Edge_4',SMESH.EDGE)
smesh.SetName(Mesh_1, 'Mesh_1')
try:
  Mesh_1.ExportMED(r'/home/D14448/carre.med',auto_groups=0,minor=41,overwrite=1,meshPart=None,autoDimension=1)
  pass
except:
  print('ExportMED() failed. Invalid file name?')


## Set names of Mesh objects
smesh.SetName(MG_CADSurf.GetAlgorithm(), 'MG-CADSurf')
smesh.SetName(MG_CADSurf_Parameters_1, 'MG-CADSurf Parameters_1')
smesh.SetName(Mesh_1.GetMesh(), 'Mesh_1')
smesh.SetName(Edge_3_1, 'Edge_3')
smesh.SetName(Edge_4_1, 'Edge_4')
smesh.SetName(Edge_1_1, 'Edge_1')
smesh.SetName(Edge_2_1, 'Edge_2')


if salome.sg.hasDesktop():
  salome.sg.updateObjBrowser()
