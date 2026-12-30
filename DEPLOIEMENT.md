# Déploiement

L'application est hébergée sur shinyapps.io, compte `monbudgetlocal`,
application `Mon_budget_local` (enregistrée dans `rsconnect/`) :
<https://monbudgetlocal.shinyapps.io/Mon_budget_local/>.

## Mettre en ligne une version

```
Rscript data-raw/09_prechauffer_cache.R   # facultatif, voir plus bas
Rscript deployer.R --essai                # tests, liste et poids des fichiers
Rscript deployer.R                        # tests, puis envoi
```

`deployer.R` refuse de déployer si un test échoue. Les fichiers exclus
sont listés dans les `.rscignore` (racine, `data-raw/`, `cache/`) :
notes, tests, scripts de préparation.

## Mentions légales et contact

`R/editeur.R` porte l'identité de l'éditeur, l'hébergeur et l'adresse de
contact des lecteurs. `deployer.R` refuse d'envoyer l'application tant que
ces champs sont vides (`--essai` le signale seulement). Changer d'hébergeur
suppose de corriger `HEBERGEUR` et le paragraphe sur les données
personnelles dans `R/pages_information.R`.

## Le cache

Les données d'une collectivité sont téléchargées depuis les portails DGFiP
et OFGL à sa première consultation, puis gardées dans `cache/`.

- **Sur shinyapps.io, le disque est éphémère.** Ce qui est écrit dans
  `cache/` après le déploiement disparaît au redémarrage de l'instance
  (mise en veille, nouvelle version). Seul le cache envoyé avec
  l'application reste.
- **Préremplissage.** `data-raw/09_prechauffer_cache.R` charge à l'avance
  les régions, les départements, les communes de 40 000 habitants et plus et
  les intercommunalités à partir de la communauté d'agglomération, soit 588
  collectivités. Il faut compter environ 10 secondes et 300 Ko pour chacune.

  Le seuil des communes se règle (`09_prechauffer_cache.R 20000`) et
  l'heure d'arrêt aussi (`--fin=11:10`). Les collectivités terminées sont
  notées dans `cache/prechauffage.txt` : relancer le script reprend la suite.
  `Rscript data-raw/09_progression.R` affiche l'avancement par strate.

  Toutes les rubriques sont couvertes, à leur ouverture. Restent
  téléchargés à la demande les choix du lecteur, soit les autres groupes et
  exercices de Comparer et les autres exercices d'Intercommunalité.
- **Fraîcheur.** Les balances DGFiP d'un exercice publié ne changent plus.
  Les exercices pas encore publiés ne sont jamais mis en cache et sont
  redemandés à chaque fois. Une absence confirmée (comptes antérieurs à la
  création d'une collectivité) est notée dans un fichier `.vide` et
  revérifiée après 90 jours. Dans `cache/ofgl/`, les fichiers `publies_`,
  `profil_` et `series_` sont redemandés après 30 jours, et l'ancienne
  copie sert encore si l'OFGL ne répond pas. Les autres n'ont pas de date
  d'expiration, comme les résultats de `cache/interco/`. Après la publication
  annuelle de l'OFGL, il faut vider `cache/ofgl/` et
  `cache/interco/`, supprimer
  `cache/prechauffage.txt`, relancer le
  préremplissage, puis redéployer. `deployer.R` affiche l'âge du plus
  ancien fichier OFGL.

## Bêta test

Le bouton « Bêta test » (`R/beta_test.R`) laisse les testeurs envoyer une
remarque sur la page, sur un élément ou sur l'ensemble du site. Il s'affiche
jusqu'à la date `BETA_FIN` incluse, à condition que Grist soit configuré.

1. Créer un compte sur <https://docs.getgrist.com>, réservé à cet usage : la
   clé d'API donne accès à tous les documents du compte.
2. Y créer un document vide.
3. Créer la clé (photo de profil, « Account settings », « Developer »).
4. Remplir `.Renviron`, à la racine du projet, avec l'adresse du document et
   la clé. Ce fichier est ignoré par git et envoyé avec l'application.
5. Lancer `Rscript data-raw/10_beta_test.R --preparer`, qui crée la table.
6. Relancer l'application, ou redéployer.

Pour lire les remarques, ouvrir le document Grist, qui s'exporte en Excel ou
en CSV, ou lancer `Rscript data-raw/10_beta_test.R` : les nouvelles
rejoignent `revue/notes.json`. L'offre gratuite de Grist compte 5 000 lignes et
3 000 appels par mois. L'application s'arrête à 80 remarques par jour et par
instance, et à 20 par visite.

À la fin du bêta test, supprimer la clé dans Grist.

## Quand une source ne répond pas

Chaque requête est limitée à 45 secondes. Une erreur passagère (réseau,
quota dépassé, erreur serveur) donne lieu à une seconde tentative. Si
l'échec persiste, la rubrique indique que les serveurs de la DGFiP et de
l'OFGL ne répondent pas et propose un bouton « Réessayer »
(`R/sources_indisponibles.R`).

Pour le vérifier en local, la configuration `shiny-panne` de
`.claude/launch.json` lance l'application sur le port 4861 avec un proxy
injoignable. Il faut alors choisir une collectivité absente du cache.

## Réglages de shinyapps.io (tableau de bord, onglet Settings)

Une session R ne traite qu'une requête à la fois. Pendant qu'un visiteur
attend un téléchargement, les autres visiteurs du même processus attendent
aussi.

- **Max worker processes** : 3 ou plus, pour répartir les visiteurs sur
  plusieurs processus.
- **Max connections per worker** : 10 à 20.
- **Instance size** : la taille par défaut devrait suffire, car le cache est
  sur disque et non en mémoire. Surveiller l'onglet Metrics.
- **Instance idle timeout** : le plus long que permet l'offre. Chaque
  réveil coûte une dizaine de secondes de démarrage.

Le plan gratuit limite les heures d'activité par mois et le nombre de
processus. Pour une bêta publique, il faut vérifier ces limites sur la page
des tarifs de shinyapps.io.

## Quotas des portails

Les portails Opendatasoft limitent le nombre de requêtes par adresse IP.
Sur shinyapps.io, tous les visiteurs partagent quelques adresses. Le cache
prérempli est donc la meilleure protection : une collectivité déjà en cache
n'envoie aucune requête.
