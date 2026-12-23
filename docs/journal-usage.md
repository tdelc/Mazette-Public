# Le journal d'usage

Le dashboard peut noter qui ouvre quoi dans un Google Sheet, sans faire
attendre l'écran. Il reste éteint tant que `PATH_USAGE` n'est pas déclarée ;
pour l'allumer, voir
[maintenance](maintenance.md#suivre-lusage-du-dashboard).

## Ce qui est noté

Une ligne par geste, à partir de la connexion. Un exemple inventé :

| JOUR | HEURE | QUI | ACTION | ONGLET | SOUS_ONGLET | CIBLE |
|---|---|---|---|---|---|---|
| 22/12/2026 | 16:17:47 | Alice | onglet | Ventes | Par produit | |
| 22/12/2026 | 16:17:49 | Alice | filtre | Ventes | Par produit | Période |
| 22/12/2026 | 16:17:51 | Alice | fin | | | |

| Colonne | Contenu |
|---|---|
| `JOUR`, `HEURE` | à l'heure de Bruxelles |
| `QUI`, `ROLE` | le `nom` lié au mot de passe, et l'identifiant (le profil) |
| `SESSION` | un code par ouverture du dashboard, pour regrouper les gestes d'une visite |
| `ACTION` | `connexion`, `onglet`, `filtre`, `bouton`, `section` (un volet déplié), `fin` |
| `ONGLET`, `SOUS_ONGLET` | où la personne se trouvait |
| `CIBLE` | le filtre, le bouton ou la section |

Les valeurs choisies ne sont pas notées : on sait que « Période » a été
changé, pas la période choisie. Un nouvel onglet est suivi sans rien ajouter
au code.

## Lire les résultats

Dans le classeur, *Insertion → Tableau croisé dynamique* : `ONGLET` en lignes,
`QUI` en colonnes, `SESSION` en valeurs avec `COUNTUNIQUE`. On obtient le
nombre de visites par onglet et par personne.

## Pourquoi l'écran n'attend pas Google

Les gestes s'accumulent en mémoire. Ils partent en un paquet toutes les cinq
minutes, ou à la fermeture d'un écran, depuis un second processus R
(`R/usage.R`). À l'essai, lancer ce processus a occupé le dashboard 15 à 29
millisecondes, pour une écriture simulée de 6 secondes.

Si Google refuse, les lignes sont gardées (5 000 au plus) et l'envoi est
retenté ; la cause est dans les journaux de l'hébergeur (« Journal d'usage non
envoyé »). Un redémarrage de l'application peut perdre quelques minutes.

## Limites

- **Un nom = un mot de passe.** Des collègues qui partagent le même mot de
  passe sont confondus : il faut une ligne par personne dans `IMPORT PASS NEW`.
- **Le journal est nominatif** : prévenez les personnes concernées.
- **Vos propres visites y figurent** : filtrez votre nom à la lecture.

## État au 22 décembre 2026

Essayé dans un navigateur sur des données simulées. L'écriture dans un vrai
Google Sheet et le comportement sur Posit Connect n'avaient pas encore été
essayés.
