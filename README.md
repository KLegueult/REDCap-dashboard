# Dashboard local de pilotage REDCap

Application R Shiny locale pour piloter des dossiers projets REDCap, suivre leur synchronisation, contrôler les métadonnées, surveiller les inclusions et produire des packs d'export reproductibles.

Le registre local SQLite est la source de vérité métier. REDCap est interrogé en lecture seule par API, et les records patients ne sont pas persistés dans SQLite.

## Prérequis

- R `>= 4.3`
- Accès au serveur REDCap et aux tokens API nécessaires
- Un trousseau local compatible avec `keyring` pour stocker les tokens

## Installation

```r
install.packages("renv")
renv::restore()
```

Si `renv` n'est pas utilisé, installer au minimum les paquets déclarés dans `DESCRIPTION`.

## Lancer l'application

```r
shiny::runApp()
```

La base locale est créée automatiquement dans `data/redcap_dashboard.sqlite`. Pour utiliser un autre chemin:

```sh
export REDCAP_DASHBOARD_DB="/chemin/redcap_dashboard.sqlite"
```

## Première utilisation

1. Ouvrir l'onglet `Paramètres` et définir l'endpoint API REDCap global.
2. Créer un `Dossier projet` dans l'onglet `Dossiers`.
3. Rattacher un ou plusieurs `Projet REDCap` avec leur PID.
4. Enregistrer le token dans le trousseau via le nom de clé affiché.
5. Définir le PID source et la règle d'inclusion si le suivi des inclusions est attendu.
6. Lancer la synchronisation depuis l'onglet `Synchronisation`.

## Utilisation

- `File d'action`: signaux prioritaires, scores santé et vue portefeuille.
- `Dossiers`: création des dossiers, rattachement des PID, règles d'inclusion.
- `Fiche dossier`: analyse par dossier, avec filtrage optionnel sur un PID précis.
- `Enregistrements`: export ZIP des records REDCap selon PID, formulaires, variables et logique REDCap.
- `Dictionnaire`: consultation et export ZIP des métadonnées, événements, bras et mapping de choix.
- `Utilisateurs` et `Accès et logs`: droits, rôles, activité et signaux d'audit.

Les exports ZIP contiennent les CSV utiles et un `manifest.json` décrivant le contexte, les filtres, les compteurs et les empreintes des fichiers.

## Tests

```r
source("tests/testthat.R")
```

## Documentation technique

La description détaillée de l'architecture est dans [`docs/architecture.html`](docs/architecture.html).
