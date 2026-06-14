# Les records REDCap sont traités en mémoire

Le dashboard peut exporter les records REDCap pendant une synchronisation pour calculer des indicateurs, mais il ne les persiste pas dans SQLite. Seuls les agrégats, métadonnées, snapshots d'activité et alertes sont conservés afin de respecter la minimisation des données et d'éviter de transformer l'outil local en miroir patient.

