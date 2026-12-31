# GrafStat — Description de données univariées

**Générer des données aléatoires et les décrire : graphiques, position, dispersion et forme, selon le niveau de mesure.**

GrafStat est une application pédagogique **R/Shiny**, en français, de statistique descriptive univariée. On choisit le niveau de mesure (nominal, ordinal, intervalle ou rapport) et la taille de l'échantillon; l'application génère les données et propose les graphiques et les indices qui conviennent à ce niveau.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/GrafStat/)

## Objectifs pédagogiques

- choisir un graphique et des indices adaptés au niveau de mesure d'une variable;
- décrire la position (mode, médiane, moyenne), la dispersion et la forme d'une distribution;
- découvrir des indices moins connus pour les variables catégorielles, comme la diversité (DMM) et le consensus de Tastle et Wierman;
- voir l'effet du nombre de classes et de la largeur de bande sur la lecture d'un histogramme ou d'une densité.

## Fonctionnalités

- génération de données selon le niveau de mesure et le nombre de catégories;
- graphiques : secteurs, barres et Pareto pour les variables catégorielles; histogramme, densité, boîte à moustaches, combinaison des trois, violon et diagramme en nuage de pluie (*raincloud*) pour les variables quantitatives; distribution cumulative et fractiles;
- réglages : étiquettes, axe vertical, nombre de classes, largeur de bande, affichage des données;
- indices de position, de dispersion et de forme, avec leurs formules et leur interprétation;
- tableau de statistiques descriptives.

## Exécuter l'application localement

```r
install.packages(c("shiny", "shinyWidgets", "ggplot2", "ggdist", "vioplot", "DT", "psych",
                   "rstatix", "modeest", "LaplacesDemon", "agrmt", "qcc", "sn"))
shiny::runApp("GrafStat")
```

## Licence

Code de l’application : GPL-3.0. Voir le fichier `LICENSE`.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
