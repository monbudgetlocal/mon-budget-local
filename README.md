# Mon budget local

Application web pour comprendre les finances des collectivités locales françaises,
à partir de données publiques.

On cherche une commune, une intercommunalité, un département ou une région. L'application
présente ses recettes et ses dépenses, son épargne, ses investissements, sa dette, ses
impôts et la place de son intercommunalité, puis la compare à des collectivités similaires.
Aucun fichier n'est à charger.

Chaque tuile donne la définition de l'indicateur, son calcul et ses précautions de lecture.

L'application est en version bêta. Un second mode, l'exploration d'un échantillon de
collectivités, est présent dans le code sans être encore ouvert aux lecteurs.

## Données

| Source | Usage |
|---|---|
| Balances comptables (DGFiP) | Montants par compte et par politique publique |
| Bases consolidées (OFGL) | Indicateurs, population et comparaisons |
| Recensement des éléments d'imposition, REI (DGFiP, diffusé par l'OFGL) | Taux, bases et produits des impôts locaux |
| BANATIC (DGCL) | Intercommunalités, syndicats et compétences |

Les données sont téléchargées à la demande depuis les portails publics, puis gardées dans
`cache/`. Les recettes, les dépenses et l'épargne brute de Marseille ont été rapprochées de
ses comptes officiels de 2024 et 2025 (`tests/testthat/test-reference-marseille.R`).

## Installer et lancer

Il faut R 4.5 et une connexion à internet. Depuis la racine du projet :

```bash
Rscript -e 'renv::restore()'                  # installe les paquets figés dans renv.lock
Rscript data-raw/01_collectivites_reference.R # construit la liste des collectivités
Rscript dev.R                                 # lance l'application sur http://127.0.0.1:4860
```

Pour lancer les tests :

```bash
Rscript tests/testthat.R
```

## Organisation du code

| Dossier | Contenu |
|---|---|
| `R/` | Calculs et écrans (modules Shiny) |
| `data-raw/` | Préparation des données |
| `tests/` | Tests |
| `www/` | Styles et scripts du navigateur |

Les dépendances sont déclarées dans `DESCRIPTION` et figées dans `renv.lock`. Le projet n'est
pas un paquet R. La mise en ligne est décrite dans `DEPLOIEMENT.md`.

## Signaler une erreur

Écrivez à monbudgetlocal@proton.me en indiquant la collectivité, la rubrique et l'année.

## Licence

Le code est publié par Thibault Lavaud-Vavasseur sous licence EUPL 1.2 (fichier
`LICENSE`, qui existe aussi [en français](https://eur-lex.europa.eu/legal-content/FR/TXT/?uri=CELEX:32017D0863)).
La bibliothèque `www/lib/html-to-image` est sous licence MIT. Les données, y compris les fichiers
préparés dans `data-raw/`, restent soumises aux conditions de leurs producteurs.
