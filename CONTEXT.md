# Dashboard Local De Pilotage REDCap

Ce contexte décrit le vocabulaire métier du pilotage local des projets REDCap administrés. Il ne décrit pas l'implémentation technique.

## Language

**Dossier projet**:
Unité métier de pilotage correspondant à une étude, demande ou activité clinique à suivre. Un dossier projet peut référencer un ou plusieurs projets REDCap.
_Avoid_: ticket, projet seul, demande brute

**Projet REDCap**:
Instance technique REDCap identifiée par un PID et rattachée à un dossier projet. Un projet REDCap peut être une production, un test, un module annexe ou un espace technique.
_Avoid_: dossier, étude

**Contexte de sélection**:
État métier courant du dashboard qui combine un dossier projet et, optionnellement, un projet REDCap sélectionné. Quand aucun projet REDCap n'est sélectionné, les vues portent sur tous les projets REDCap du dossier projet.
_Avoid_: filtre UI, sélection Shiny, scope technique

**PID source**:
Projet REDCap principal utilisé pour mesurer les inclusions d'un dossier projet. Les autres PID rattachés ne contribuent pas à la cadence d'inclusion par défaut.
_Avoid_: PID principal, projet maître

**Règle d'inclusion**:
Règle locale rattachée au PID source qui définit le champ date d'inclusion et, si besoin, la logique REDCap utilisée pour restreindre les enregistrements comptés. Elle sert à calculer les agrégats d'inclusion sans persister les records patient.
_Avoid_: filtre d'export, critère statistique

**Contrat Export pack**:
Interface fichier produite par le dashboard pour transmettre à Atlas un projet REDCap analysable: un manifest, un dictionnaire, un mapping de choix et des fichiers d'enregistrements par formulaire. Le contrat est porté par le module partagé RedcapPack afin que le dashboard reste responsable de l'extraction REDCap et qu'Atlas reste responsable de l'analyse.
_Avoid_: convention ZIP implicite, dépendance Atlas

**Registre local**:
Base locale qui porte les décisions, statuts, tâches et suivis de pilotage. Elle est la source de vérité métier du dashboard.
_Avoid_: miroir REDCap, copie REDCap

**Contrat de persistance du registre local**:
Règle explicite qui décrit les tables, colonnes et valeurs que le registre local peut persister. Elle autorise les décisions, métadonnées et snapshots agrégés, mais interdit les records patient REDCap bruts et les secrets.
_Avoid_: schéma SQLite brut, convention implicite

**Snapshot du registre local**:
Photographie agrégée issue d'une synchronisation ou d'un import, conservée dans le registre local. Pour une clé métier donnée, le dashboard utilise le snapshot le plus récent, départagé par l'ordre d'insertion si deux lignes ont la même date.
_Avoid_: record REDCap, cache brut

**Règle de qualité REDCap**:
Règle Data Quality configurée dans REDCap pour contrôler la saisie sur l'ensemble des enregistrements d'un projet. Le pilotage suit surtout les volumes et tendances d'anomalies.
_Avoid_: contrôle qualité générique, rapport qualité

**Roadmap**:
Liste ajustable des actions réglementaires et concepteur nécessaires pour conduire un dossier projet. Elle combine tâches internes et dépendances externes.
_Avoid_: checklist figée, backlog produit

**État de pilotage**:
Statut métier du dossier projet, distinct de la phase technique REDCap. Il indique si le dossier est à cadrer, en cours, en attente, bloqué, conforme ou clôturé.
_Avoid_: phase REDCap, statut technique

**Signal de pilotage**:
Alerte canonique calculée depuis le registre local, les agrégats REDCap synchronisés et les tâches de roadmap. Elle porte la catégorie, le détail et la sévérité utilisés ensuite par les projections d'affichage.
_Avoid_: notification d'interface, règle du tableau
