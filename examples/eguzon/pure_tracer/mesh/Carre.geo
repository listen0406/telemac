lc = 0.07;

Point(1) = {-Pi/2,0,0,lc};
Point(2) = {Pi/2,0,0,lc};
Point(3) = {Pi/2,Pi,0,lc};
Point(4) = {-Pi/2,Pi,0,lc};

Line(1) = {1,2};
Line(2) = {2,3};
Line(3) = {3,4};
Line(4) = {4,1};

Line Loop(1) = {1, 2, 3, 4};

Plane Surface(1) = {1};

Physical Curve("bord1D",1) = {1,2,3,4};
Physical Surface("Surface2D", 2) = {1};

//h = Pi;
//h = 1;

//out[] = Extrude {0,0,h} {Surface{1}; Layers{2};};

//Printf("taille de out: '%g'",#out[]);

//Surface Loop(128) = {out[0],out[1],out[2],out[3],out[4],out[5]};
//Volume(129) = {128};

//Physical Volume("Volume",4) = {129};
//Physical Surface("bord2D",3) = {128};

//Mesh.Format = 1; // msh output format
//Mesh.MshFileVersion = 2.2; 
//Save "Mesh.msh";
