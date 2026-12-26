# Analyses de budget

Deux scripts à lancer à la main pour le bilan de l'année et le budget de la
suivante. Ils ne font pas partie du dashboard : rien ici n'est chargé par
`global.R`.

## Lancer

Depuis la racine du dépôt, dans RStudio, avec les tables à jour dans
l'environnement (dashboard ouvert, ou `connexion_ou_creation()` lancé). Sans
tables, chaque script charge le cache local le plus récent de `outputs/`.

```r
source("analyses/budget/01_ratios_semaine.R")   # ou ligne par ligne
source("analyses/budget/02_projection_ca.R")
```

Les paramètres (années, hausse de prix, cellules pleines, fermetures...) sont
en tête de chaque script. Les sorties (CSV, graphiques) vont dans
`outputs/budget/`, qui n'est pas versionné : ce sont des chiffres réels.

## 01 — Les ratios de la semaine d'objectif

L'objectif mensuel se répartit sur les jours selon `RATIOS_OBJECTIF_SEMAINE`
(`R/objectifs.R`). Le script :

1. mesure les poids réels de chaque jour (CA moyen d'un jour ouvert), année
   par année, à la moyenne et à la médiane ;
2. donne l'atteinte des objectifs de l'année par jour de semaine. La colonne
   qui compte est **l'atteinte relative** (atteinte du jour / atteinte de son
   mois) : au-dessus de 100 %, le jour est sous-pondéré ;
3. regarde si les poids changent avec la saison (terrasse avril-septembre)
   ou le mois ;
4. teste honnêtement : ratios estimés sur l'an passé, jugés sur l'année du
   bilan, contre les ratios actuels (erreur de l'objectif journalier à CA
   mensuel connu, et biais par jour) ;
5. propose des ratios arrondis au demi-point, prêts à coller.

Changer les ratios ne modifie que les objectifs calculés au prochain import.

## 02 — La projection du CA

L'année de base est complétée jusqu'au 31/12 (jours manquants = même mois ×
jour de l'an passé × évolution de l'année), puis découpée en cellules mois ×
jour de semaine × service (Jour 8 h-16 h, Soir). Chaque cellule donne un CA
moyen par jour calendaire, multiplié par le nombre de ces jours dans l'année
cible (effet calendrier), puis par la croissance :

- **prix** : partout, y compris là où on est plein ;
- **volume** : seulement sur les cellules non pleines (samedi et dimanche midi
  par défaut). En mode *gradué*, le volume est pondéré par la place qui reste
  (1 − remplissage relatif, la meilleure cellule du mois valant 1).

Le script sort le total par scénario, le détail par mois et par jour ×
service, une courbe de sensibilité (3 % de prix + 0 à 10 % de volume), les
ratios de semaine qu'implique la projection, et les objectifs mensuels au
format du classeur (HTVA ventilé 6 / 12 / 21 % selon les parts de l'année de
base, TVAC).

## Tests

`tests/test_budget.R`, sur des ventes simulées dont on connaît la vérité.
