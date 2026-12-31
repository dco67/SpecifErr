# Erreurs de spécification

**Voir les conséquences des erreurs de spécification en régression.**

Cette application Shiny, entièrement en français, fait partie de [DCStats](https://dcstats.org), un ensemble gratuit d'applications et de manuels pour apprendre les statistiques.

- [Utiliser l'application en ligne](https://shiny.dcstats.org/SpecifErr/)
- [Consulter le manuel pédagogique](https://dcstats.org/simRegDiag/chapters/01-cadre.html)

## Dans l'application

- Introduction
- Concepts théoriques
- Décomposition de la variance
- Représentation graphique
- Analyses numériques
- Simulation
- Laboratoire

## Exécuter l'application localement

Installez R, puis les paquets nécessaires :

```r
install.packages(c("shiny", "bslib", "DT", "lmtest", "shinyjs", "ggplot2", "VennDiagram", "gridExtra"))
```

Depuis le dossier du dépôt :

```r
shiny::runApp()
```

## Licence

Code de l'application : GPL-3.0. Voir le fichier `LICENSE`.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
