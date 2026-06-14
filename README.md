# Dashboard local de pilotage REDCap

Application locale R Shiny pour suivre les dossiers projets REDCap administrés par Kevin Legueult.

Le registre local SQLite est la source de vérité métier. REDCap est interrogé en lecture seule par API ou enrichi par imports CSV issus de l'Outil de requête de base de données.

## Démarrage

```r
install.packages(c("shiny", "bslib", "DBI", "RSQLite", "data.table", "httr2", "jsonlite", "keyring", "testthat"))
shiny::runApp()
```

La base locale est créée automatiquement dans `data/redcap_dashboard.sqlite`.

## Synchronisation REDCap

L'onglet `Synchronisation` interroge REDCap en lecture seule pour chaque PID configuré. La couche API collecte ce que le token autorise: informations projet, metadata, records en mémoire, utilisateurs, rôles, Data Access Groups, bras, events, instruments, formulaires répétés et logs.

Chaque endpoint est journalisé séparément comme `ok`, `refuse` ou `erreur`. Un refus partiel ne bloque donc pas les autres indicateurs.

## Sécurité

Les tokens API REDCap ne sont jamais stockés dans SQLite. L'application utilise le trousseau local macOS via `keyring` et conserve seulement les noms de clés.

Les records REDCap sont lus uniquement pendant la synchronisation, puis supprimés de la mémoire R. SQLite conserve seulement des métadonnées, statuts, snapshots d'activité et agrégats.

## Tests

```r
source("tests/testthat.R")
```
