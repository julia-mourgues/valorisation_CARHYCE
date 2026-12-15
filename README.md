# **Valorisation des données CARHYCE**

Ce dépôt contient les fonctions et scripts R Markdown utilisés par l'OFB Normandie (Service Régional Connaissance) 
pour la valorisation des données **CARHYCE**.

La valorisation est faite à 3 échelles:
- Régionale
- Par hydro-éco-région de niveau 2
- Départementale


Avant de commencer, il faut télécharger mon dépot et restaurer l'installation des packages

```r
# Pour restaurer l'installation des packages
renv::restore()
```

Il faut commencer par faire tourner les scripts de préparation des données, dans le dossier "Script", en suivant leur numérotation.

Puis il faut se rendre dans le dossier "Report" et faire tourner les scripts:
 - "generer_rapport_region.R"
 - "generer_rapport_departement.R"
 
Les rapport générés doivent être complétés ensuite sur word, en faisant l'analyse des résultats.
 
⚠ Penser à adapter les chemins d'accès des fichiers d'entrée et de sortie.