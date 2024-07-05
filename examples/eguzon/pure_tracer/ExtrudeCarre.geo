Include "Carre.geo";

h = Pi;
nbLayers = 40;

out[] = Extrude {0,0,-h} {Surface{1}; Layers{nbLayers};};

//Printf("taille de out: '%g'",#out[]);

//Surface Loop(128) = {out[0],out[1],out[2],out[3],out[4],out[5]};

//Volume(129) = {128};

Physical Surface("bord1",3) = {out[0],out[1],out[2],out[3],out[4]};
Physical Surface("bord2",4) = {out[5]};
Physical Volume("Domaine",1) = {out[1]};

Mesh.Algorithm3D = 1; // 3D mesh algorithm (1=Delaunay, 4=Frontal)
//Mesh.SubdivisionAlgorithm = 2;

//Printf("nb prism : '%d' ",Mesh.NbPrisms);

Save "ExtrudedCarre1.msh"; 
