# ADR 0003 - RedcapPack porte le Contrat Export pack

## Statut

Acceptee.

## Contexte

Dashboard produit des ZIP REDCap et Atlas les lit comme Export packs. Le format etait une convention locale: Dashboard calculait les fichiers, les checksums et le manifest, tandis qu'Atlas reimplementait la lecture et le resume. Cette duplication rendait la seam Dashboard vers Atlas shallow et exposait les deux applications aux divergences silencieuses.

## Decision

Le Contrat Export pack est porte par le module partage `RedcapPack`. Dashboard garde l'implementation REDCap: authentification, selection, appel API, exclusion nominative et decoupage metier. RedcapPack garde l'interface fichier: `manifest.json`, `dictionnaire.csv`, `mapping_choix.csv`, `enregistrements/*.csv`, schema `redcap-pack.v2`, checksums, validation et resume de base.

Le format canonique reste CSV plus JSON. Les caches analytiques plus performants, par exemple Parquet, doivent rester des optimisations internes d'Atlas et ne deviennent pas le contrat d'echange.

## Consequences

Dashboard gagne de la locality sur l'export: les bugs de manifest et de layout ZIP se corrigent dans RedcapPack. Atlas gagne le meme leverage en lecture et validation, sans dependre de l'implementation du dashboard.
