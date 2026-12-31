# QualFit — Qualité d’ajustement en régression linéaire

**Une même corrélation peut cacher des nuages très différents : R² ne suffit pas pour juger d’un modèle.**

QualFit est une application pédagogique **R/Shiny**, en français. Elle montre ce que le coefficient de détermination dit, et ce qu’il ne dit pas, à l’aide de données simulées dont le mécanisme est connu.

- [Utiliser l’application en ligne](https://shiny.dcstats.org/QualFit/)
- [Consulter le manuel pédagogique](https://dcstats.org/QualFit/)

## Fonctionnalités

| Onglet | Contenu |
| --- | --- |
| Introduction | Ce que mesure R², quartet d’Anscombe, situations trompeuses. |
| Galerie cannonball | Seize nuages de même corrélation, dont on peut révéler le mécanisme. |
| Simulation | Courbure, hétéroscédasticité, queues lourdes, asymétrie, valeurs perturbées; diagnostics, interprétation et répétitions. |

## Exécuter l’application localement

```r
install.packages(c("shiny", "bslib", "plotly", "lmtest", "cachem", "rlang", "remotes"))
remotes::install_github("janhove/cannonball")
shiny::runApp("QualFit")
```

## Licence

Code de l’application : GPL-3.0. Voir le fichier `LICENSE`.

Manuel (dossier `manuel/`) : [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/deed.fr). Vous pouvez le copier, l’adapter et le distribuer à des fins non commerciales, en citant l’auteur et en partageant vos adaptations sous la même licence.

## Auteur

Daniel Coulombe, Ph.D. — <https://dcstats.org>
