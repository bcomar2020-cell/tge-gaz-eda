# Le prix du gaz naturel sur la TGE à l'automne 2026 : analyse exploratoire en R

Projet d'Analyse Exploratoire de Données & Data Storytelling
1re année Élèves-Ingénieurs en Statistique & Analyse de l'Information.

## Question
À l'automne 2026, le prix du gaz sur la Bourse polonaise de l'énergie (TGE)
dépend-il du jour de la semaine, ou d'une tendance de fond ?

## Données
Fichier des prix du gaz naturel récupéré par **scraping** (package `rvest`) de la page
[tge.pl/Statistic-data](https://tge.pl/Statistic-data).
Période étudiée : journées gazières du 01/09/2026 au 31/10/2026.

**Découverte :** le fichier contient 1 465 lignes « horaires » mais seulement 61 prix :
le prix est fixé par **journée gazière** (de 6 h à 6 h) et répété sur ses 24 heures.
L'analyse porte donc sur 61 journées gazières.

## Principaux résultats
- Prix moyen : 344 PLN/MWh en septembre, 388 en octobre (+13 %).
- Tendance : +1,75 PLN/MWh par jour (régression linéaire, R² = 0,57).
- Écart-type multiplié par 2,6 entre septembre et octobre.
- Aucun effet du jour de la semaine (Kruskal-Wallis, p = 0,993 ; Wilcoxon semaine/week-end, p = 0,766).

## Lancer le projet
1. Installer R (version 4.1 ou plus) et RStudio.
2. Télécharger ce dépôt (bouton vert **Code → Download ZIP**), puis le dézipper.
3. Ouvrir `analyse_gaz_tge.R` dans RStudio.
4. Menu **Session → Set Working Directory → To Source File Location**.
5. Cliquer sur **Source**. Les packages manquants s'installent automatiquement.

## Contenu du dépôt
| Dossier / fichier | Rôle |
|---|---|
| `analyse_gaz_tge.R` | Script complet : scraping, nettoyage, statistiques, graphiques, tests |
| `data/` | Fichier Excel téléchargé et tableaux de résultats (CSV) |
| `figures/` | Graphiques ggplot2 (PDF et PNG) |
| `poster/` | Code LaTeX et PDF du poster A0 |

## Utilisation de l'IA
Partielle : aide au débogage du code R et de la compilation LaTeX.
