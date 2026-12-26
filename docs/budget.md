# Le suivi du budget

L'onglet Budget compare chaque poste à son budget, au mois, au trimestre et à
l'année, hors TVA. Cette page dit d'où viennent les montants et quels choix
ont été faits. Le code est dans `R/budget.R`.

L'onglet est réservé aux profils `admin` et `support`, parce qu'il montre les
rémunérations. C'est pour cela qu'il n'est pas dans Maintenant, que tout le
monde voit.

## Le budget

Il est lu dans les onglets « IMPORT OBJECTIFS » du classeur, comme l'objectif
de CA. Huit postes, reconnus à leur numéro de compte en première colonne :

| Poste | Compte | Budget à date réparti selon | Tant que la comptabilité manque |
|---|---|---|---|
| Chiffre d'affaires | 70 | l'objectif de CA de chaque jour | sans objet : il vient toujours de la caisse |
| Subsides et autres produits | 74 | les jours du calendrier | niveau habituel, au prorata des jours |
| Matières premières | 60 | l'objectif de CA de chaque jour | part habituelle du CA × CA encaissé |
| Rémunérations | 62 | les jours d'ouverture | coût des heures pointées × calage |
| Frais généraux | 61 | les jours du calendrier | niveau habituel, au prorata des jours |
| Taxes, accises, divers | 64 et 66 | les jours du calendrier | niveau habituel, au prorata des jours |
| Charges financières | 65 | les jours du calendrier | niveau habituel, au prorata des jours |
| Amortissements | 63 | les jours du calendrier | niveau habituel, au prorata des jours |

« Habituel » est la médiane des six derniers mois fiables. Le calage est la
médiane, sur ces mois, du rapport entre rémunérations comptabilisées et heures
pointées.

## Lire la source d'un montant

- **Caisse** : le CA.
- **Comptabilisé** : le montant de la comptabilité.
- **Provisoire** : le mois vient de finir. Les matières peuvent alors paraître
  trop belles, simplement parce que des factures manquent.
- **Estimé** : pas encore comptabilisé.

Au trimestre, un seul mois estimé suffit à rendre le poste estimé ; la source
dit alors lequel.

## Les choix faits

- **Couleurs** : vert si le budget est tenu, ambre jusqu'à 5 % ou 100 € de
  dépassement, rouge au-delà. Pour la marge et le résultat, la tolérance est de
  2 % du CA budgété.
- **Matières jugées à CA égal** : en acheter plus parce qu'on vend plus n'est
  pas un dépassement.
- **CA pris dans la caisse** : le résultat peut différer légèrement de celui de
  Compta.
- **Frais généraux limités au compte 61**, comme dans le classeur ; Compta y
  ajoute les comptes 64 et 66.
- **Fin de période** : pour le CA et les rémunérations estimées, le réalisé
  plus le reste au budget. Au trimestre, un mois pas encore commencé compte
  pour son budget.
- **Pas de vue par semaine** : une première version existait, retirée le 22
  décembre 2026 parce qu'elle n'était pas concluante. Seuls le CA et le travail
  se suivent vraiment à la semaine. Le code est dans le commit `0b1a517`.

## Préparer l'année suivante

« Budget → L'année prochaine » part de l'année en cours et propose un budget
mois par mois. En janvier, on peut encore y choisir l'année qui commence. Le
code est dans `R/budget_suivant.R`.

**La base**, poste par poste et mois par mois : la comptabilité quand elle est
là (la caisse pour le CA), sinon l'estimation du volet Budget. Un mois pas
encore commencé prend son budget. Une ligne sous le résumé dit de quoi elle est
faite.

**Les hypothèses** : une hausse en % et un montant en plus (ou en moins) par
poste.

| Poste | Calcul |
|---|---|
| CA | base × calendrier × (1 + prix) × (1 + clients en plus) + montant |
| Matières | base × volume vendu × (1 + hausse) + montant |
| Autres | base × (1 + hausse) + montant |

- « Inflation générale » remplit la hausse du CA, des matières, des
  rémunérations et des frais généraux. Les 3 % de départ sont une hypothèse à
  remplacer, pas une prévision.
- Les « clients en plus » ne comptent pas le samedi et le dimanche midi, où la
  salle est pleine.
- Les matières suivent les clients, pas les prix de la carte.
- Le calendrier compare le nombre de chaque jour de semaine dans le mois. Les
  jours fériés et les fermetures ne sont pas corrigés.

**Les mois** : le CA garde la saison de la base, les matières le suivent, le
reste est en douze parts égales. Le découpage se change poste par poste.
L'arrondi d'un mois est rattrapé par le suivant, pour garder le total.

**L'export** est un CSV dans la forme d'un onglet « IMPORT OBJECTIFS ». Les
ventes y sont partagées par taux de TVA selon les comptes 700200, 700300 et
700400 de l'année de base, ou par moitié (12 et 21 %) si la comptabilité ne les
distingue pas. Dans le classeur : *Fichier → Importer → Insérer une nouvelle
feuille*, puis la renommer « IMPORT OBJECTIFS AAAA ». Le dashboard n'écrit pas
dans le classeur, et les réglages ne sont pas gardés d'une visite à l'autre.

## Ajouter une année à la main

1. Copier le dernier onglet « IMPORT OBJECTIFS AAAA », changer l'année dans son
   nom et dans les dates des mois, puis remplacer les montants.
2. Garder les lignes de ventes par taux de TVA et les numéros de compte en
   première colonne.
3. Ne laisser aucune ligne vide avant « Résultat avant impôt » : la lecture
   s'arrête à la première.

L'import suivant lit l'onglet sans rien changer au code. Sans cet onglet, il n'y
a aucun objectif pour l'année, pas même pour le CA. L'import recalcule aussi le
résultat poste par poste et prévient dans son journal s'il ne retombe pas sur
celui du classeur ; c'est le cas de 2025, où les mois de CA ne font pas le
total annuel.

## Si le budget n'est pas chargé

Un cache fabriqué par un import plus ancien ne contient pas le budget. Un
bandeau propose alors « Lire le budget dans le classeur » : le bouton n'écrit
rien, et il faut recommencer après un redémarrage de l'application.

## Limites connues

- Les budgets 2022 et 2023 du classeur sont des copies de 2026, sauf le CA : ils
  ne sont pas lus.
- Sur téléphone, les étiquettes du graphique se chevauchent et les tableaux
  défilent sur le côté.
