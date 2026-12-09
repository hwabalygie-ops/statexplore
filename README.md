# statexplore

Exploration et controle qualite automatises d'un jeu de donnees sous R.

## Installation

```r
# install.packages("remotes")
remotes::install_github("VOTRE_PSEUDO_GITHUB/statexplore")
```

## Exemple rapide

```r
library(statexplore)

donnees <- donnees_exemple(n = 150, graine = 123)
resultat <- explorer(donnees, variable_groupe = "groupe")
resultatqualiterapport_anomalies
resultat\$descriptif
resultatdistributionnormalite
```
