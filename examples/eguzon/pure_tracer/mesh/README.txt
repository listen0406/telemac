Dans ce dossier ce trouve des fichiers de maillage au format .msh (version 2.2) ce sont des fichiers de maillage obtenues avec GMSH

Les fichiers carrei.msh (i=0,...,3) correspondent au maillage 2D de la surface libre avec un niveau de raffinement croissant en fonction de i

Le but est de comparer l'ordre de convergence de la méthode des éléments finis, implémenté dans T3D vs FF++

Le fichier ExtrudeCarre.geo nous sert à extruder sur la verticale le maillage 2d de la surface libre de sorte à obtenir un maillage 3D thetrahédrique similaire au maillage 3D que T3D générera, il faut faire attention à choisir le même nombre de plan -1 que dans le fichier ../t3d_carre.cas 
