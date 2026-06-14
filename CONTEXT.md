# Dashboard Local De Pilotage REDCap

Ce contexte décrit le vocabulaire métier du pilotage local des projets REDCap administrés. Il ne décrit pas l'implémentation technique.

## Language

**Dossier projet**:
Unité métier de pilotage correspondant à une étude, demande ou activité clinique à suivre. Un dossier projet peut référencer un ou plusieurs projets REDCap.
_Avoid_: ticket, projet seul, demande brute

**Projet REDCap**:
Instance technique REDCap identifiée par un PID et rattachée à un dossier projet. Un projet REDCap peut être une production, un test, un module annexe ou un espace technique.
_Avoid_: dossier, étude

**PID source**:
Projet REDCap principal utilisé pour mesurer les inclusions d'un dossier projet. Les autres PID rattachés ne contribuent pas à la cadence d'inclusion par défaut.
_Avoid_: PID principal, projet maître

**Registre local**:
Base locale qui porte les décisions, statuts, tâches et suivis de pilotage. Elle est la source de vérité métier du dashboard.
_Avoid_: miroir REDCap, copie REDCap

**Règle de qualité REDCap**:
Règle Data Quality configurée dans REDCap pour contrôler la saisie sur l'ensemble des enregistrements d'un projet. Le pilotage suit surtout les volumes et tendances d'anomalies.
_Avoid_: contrôle qualité générique, rapport qualité

**Roadmap**:
Liste ajustable des actions réglementaires et concepteur nécessaires pour conduire un dossier projet. Elle combine tâches internes et dépendances externes.
_Avoid_: checklist figée, backlog produit

**État de pilotage**:
Statut métier du dossier projet, distinct de la phase technique REDCap. Il indique si le dossier est à cadrer, en cours, en attente, bloqué, conforme ou clôturé.
_Avoid_: phase REDCap, statut technique

