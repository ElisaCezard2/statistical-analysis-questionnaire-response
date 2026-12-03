# Analyse statistique des facteurs associés au taux de réponse aux questionnaires

## Présentation du projet

Ce projet porte sur l'analyse statistique des facteurs susceptibles d'être associés au niveau de réponse à des questionnaires.

L'objectif est d'étudier les relations entre plusieurs caractéristiques de l'envoi des questionnaires et le niveau de réponse observé, à l'aide de méthodes statistiques descriptives et inférentielles.

Le projet mobilise le langage **R** pour préparer les données, réaliser les analyses statistiques et produire des visualisations.

## Objectifs

- Décrire la répartition du niveau de réponse.
- Étudier les associations entre le niveau de réponse et différentes caractéristiques :
  - le mode d'envoi ;
  - le jour d'envoi ;
  - la présence ou l'absence d'une relance ;
  - le bassin géographique.
- Identifier les facteurs associés au niveau de réponse à l'aide de modèles statistiques.
- Comparer les résultats des analyses univariées et multivariées.
- Présenter les résultats sous forme de graphiques.

## Méthodologie

Le projet est organisé en trois étapes principales.

### 1. Analyse univariée

L'analyse univariée permet d'étudier séparément la relation entre chaque variable explicative et le niveau de réponse.

Les méthodes utilisées comprennent :
- des statistiques descriptives ;
- des tableaux de contingence ;
- des tests d'association (test du Chi-deux ou test exact de Fisher selon les effectifs) ;
- des régressions logistiques univariées.

### 2. Analyse multivariée

Une régression logistique multivariée est utilisée afin d'étudier l'association entre plusieurs variables explicatives et le niveau de réponse, en tenant compte simultanément de leurs effets.

Cette étape permet notamment :
- d'estimer les odds ratios ;
- de calculer les intervalles de confiance à 95 % ;
- d'évaluer la significativité statistique des variables ;
- de comparer le modèle complet au modèle nul.

### 3. Visualisation des résultats

Des graphiques sont produits afin de faciliter l'interprétation des résultats :
- répartition globale du niveau de réponse ;
- répartition selon le mode d'envoi ;
- répartition selon le jour d'envoi ;
- répartition selon la présence d'une relance ;
- répartition selon le bassin géographique.

## Structure du projet

```text
statistical-analysis-questionnaire-response/
│
├── R/
│   ├── 01-analyse-univariee.R
│   ├── 02-analyse-multivariee.R
│   └── 03-visualisations.R
│
├── data/
│   └── Fichier Excel source (non publié)
│
├── figures/
│   └── Graphiques générés localement
│
├── .gitignore
└── README.md
```

## Environnement technique

**Langage :**
- R

**Principaux packages :**
- `readxl` : importation des données Excel ;
- `dplyr` : manipulation et préparation des données ;
- `broom` : structuration des résultats des modèles statistiques ;
- `tibble` : manipulation des tableaux ;
- `purrr` : automatisation de certaines opérations ;
- `ggplot2` : création des graphiques ;
- `scales` : formatage des axes et des pourcentages.

## Exécution du projet

### Prérequis

- Installer R ;
- Installer RStudio ;
- Placer le fichier Excel source dans le dossier local `data/`.

### Ordre d'exécution

Les scripts doivent être exécutés depuis la racine du projet, dans l'ordre suivant :

1. `R/01-analyse-univariee.R` : analyse univariée ;
2. `R/02-analyse-multivariee.R` : analyse multivariée ;
3. `R/03-visualisations.R` : génération des graphiques.

Les packages nécessaires sont installés automatiquement lorsqu'ils sont absents de l'environnement R.

## Précautions d'interprétation

Les analyses mettent en évidence des associations statistiques, mais ne permettent pas à elles seules d'établir des relations de causalité.

Les résultats doivent également être interprétés en tenant compte :
- des données manquantes ;
- des effectifs parfois limités dans certaines catégories ;
- des limites liées à la catégorisation du niveau de réponse ;
- des intervalles de confiance et de l'incertitude statistique.

## Confidentialité

Le fichier Excel source et les données individuelles ne sont pas inclus dans ce dépôt.

Les graphiques issus des données réelles sont conservés localement et ne doivent pas être publiés sans autorisation.

Ce dépôt présente principalement les méthodes d'analyse, les scripts R et la démarche statistique mise en œuvre.

## Compétences mobilisées

- Préparation et nettoyage de données ;
- Analyse statistique descriptive ;
- Tests d'hypothèses ;
- Régression logistique univariée et multivariée ;
- Interprétation des odds ratios et des intervalles de confiance ;
- Visualisation de données avec `ggplot2` ;
- Organisation et documentation d'un projet d'analyse sous Git et GitHub.
