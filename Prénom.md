### Evolution des prénoms en France - INSEE

## Comment la popularité des prénoms a-t-elle évolué au fil des générations ?

## 1.Présentation de l'application shiny: 
### Présentation général du tableau de bord
![Description de l'image](prénom.png)

Cette première capture présente le tableau de bord interactif développé avec R Shiny. La partie gauche permet de filtrer les données selon le sexe, les prénoms et la période étudiée. L'utilisateur peut également choisir une année pour afficher un classement des prénoms les plus attribués. La partie droite présente plusieurs indicateurs ainsi que quatre onglets permettant d'explorer les résultats, les classements, les données et la méthodologie.

### Graphique en barres horizontales donnant les prénoms les plus attribués
![Description de l'image](graphiqueprénom.png)

Ce graphique en barres horizontales présente les prénoms masculins les plus attribués pour une année donnée. Il permet de comparer facilement le nombre d'attributions de chaque prénom et d'identifier les plus populaires. Sur les données affichées, Gabriel arrive en première position avec 4 625 attributions, devant Noah avec 3 465 et Léo avec 3 420. Gabriel domine le classement en 2025, chez les prénoms Masculin. 


### Consultation des données 
![Description de l'image](donnéeprénom.png)

Cet onglet présente les données utilisées dans l'analyse sous forme de tableau. Chaque ligne indique une année de naissance, un prénom, une catégorie de sexe et le nombre d'attributions correspondant. Les résultats peuvent être consultés directement dans l'application et téléchargés au format CSV pour une analyse complémentaire.

## 2.Règles d'intégrité des visualisations
17 – Échelle appropriée:	Les graphiques en barres commencent à zéro pour ne pas exagérer les différences.
18 – Type de graphique:	Les courbes représentent l'évolution dans le temps et les barres permettent de comparer des catégories.
20 – Éviter les doubles axes:	Les graphiques utilisent une seule échelle pour représenter les effectifs.
22 – Rapport hauteur/largeur:	Les dimensions des graphiques sont définies pour conserver une bonne lisibilité.
24 – Cohérence des couleurs:	Les couleurs des prénoms restent cohérentes dans le graphique d'évolution.

Pour lancer l'application, il faut prendre le code dans le fichier "application (3). R".
Source de donnée: https://www.data.gouv.fr/datasets/fichier-des-prenoms-depuis-1900
