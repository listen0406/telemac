Objectif : Retrouver les résultats en dépôt de Cavalcade (Lefort 2014) ['Canal_Depot_Lefort.xlsx']
Problème : Vitesse différente de Cavalcade ('vitesse_cavalcade_dx10m.png')


Géométrie : Canal pente 1% puis 0.5% avec interpolation des profils tous les 10m (au lieu de 100m dans Cavalcade)
Noyau : SARAP
CL : Q=100m3/s / Condition aval : hauteur critique (fournie par Cavalcade)

Remarque : 
On a interpolé tous les 10m entre les sections car sinon vitesse chaotique (géométrie : 'canal_depot_no_mesh.geo'--> Froude résultat 'Fr_courlis_no_mesh.png')
Le Froude est lissé si maillage à 10m --> 'fr_mesh10m.png'
Mais les résultats hydrauliques restent quand même différents de ceux de Cavalcade à t0 ['Canal_Depot_Lefort.xlsx']