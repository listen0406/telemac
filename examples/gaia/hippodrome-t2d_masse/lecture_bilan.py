def find_value_in_file(file_path, keyword):
    with open(file_path, 'r') as file:
        for line in file:
            if keyword in line:
                # Trouver la position du mot clé dans la ligne
                start_index = line.find(keyword) + len(keyword)
                # Extraire la valeur après le mot clé
                value = line[start_index:].strip()
                return value
    return None

# Exemple d'utilisation
file_path = 'votre_fichier.txt'
keyword = 'votre_mot_clé'
value = find_value_in_file(file_path, keyword)
if value:
    print(f'La valeur trouvée pour "{keyword}" est : {value}')
else:
    print(f'Le mot clé "{keyword}" n\'a pas été trouvé dans le fichier.')