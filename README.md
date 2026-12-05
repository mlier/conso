# Conso

Boîte à outils Haskell pour **récupérer, conserver et consulter ses données de consommation d'énergie** en France : électricité (Enedis, via les webservices SGE) et gaz (GRDF, via les webservices ADICT). Les données sont stockées localement dans des bases SQLite, une par site, que l'on consulte ensuite en ligne de commande (histogrammes dans le terminal, bilan d'un site).

## Objectif

- **Un point d'entrée unique**, `conso-registre`, pour inscrire un point de livraison, ingérer ses données et les consulter.
- **Des données chez soi** : tout est stocké en local dans `~/.conso`, sans service tiers.
- **Électricité et gaz sur un même site** : un PRM (Enedis) et un PCE (GRDF) peuvent être rattachés au même site logique.
- **Des briques réutilisables** : chaque API et chaque stockage est une bibliothèque indépendante, utilisable seule.

## Vue d'ensemble

```
 Enedis SGE (SOAP) ───────┐
 Enedis SFTP (fichiers    ├───► conso-elec-sge ──► conso-site-db-elec ─┐
 Rxx chiffrés) ───────────┘                                            │
                                                                       ├─► conso-registre  (CLI)
 GRDF ADICT (REST) ───────────► conso-gaz-adict ─► conso-site-db-gaz ──┤
                                                                       │
                                conso-site-db (registre) ──────────────┘

 ~/.conso/registry.db                  registre : PRM / PCE ↔ UUID de site
 ~/.conso/sites/<xx>/<yy>/<uuid>.db    une base SQLite par site (tables elec_* et gaz_*)
```

## Les packages

| Package | Rôle | Documentation |
|---------|------|---------------|
| `conso-registre` | Exécutable : lister, inscrire, ingérer, afficher, consulter le bilan d'un site, supprimer | [README](conso-registre/README.md) |
| `conso-site-db` | Registre central PRM/PCE → UUID de site, types et règles communes (bibliothèque pure, sans dépendance API) | [README](conso-site-db/README.md) |
| `conso-site-db-elec` | Stockage SQLite, ingestion, analyse et export des données électricité | [README](conso-site-db-elec/README.md) |
| `conso-site-db-gaz` | Stockage SQLite et ingestion des données gaz | [README](conso-site-db-gaz/README.md) |
| `conso-elec-sge` | Client SOAP Enedis SGE (CLI/TUI) et `manage-rfiles` (téléchargement SFTP et déchiffrement des fichiers Rxx) | [README](conso-elec-sge/README.md) |
| `conso-gaz-adict` | Client REST GRDF ADICT, OAuth2 (CLI/TUI) | [README](conso-gaz-adict/README.md) |

## Comment ça marche

1. **Inscrire** (`inscrire prm` / `inscrire pce`) : le site est créé dans le registre (UUID) et l'accès aux données est demandé à Enedis (services SGE) ou à GRDF (droit d'accès ADICT). Un PRM et un PCE peuvent partager un site ; le code postal est vérifié pour éviter les rattachements incohérents.
2. **Ingérer** (`ingerer elec` / `ingerer gaz`) :
   - *électricité* : Enedis dépose des fichiers chiffrés sur un serveur SFTP (R63 courbes de charge, R64 index, R65 énergies, R66 puissances maximales, R67 mesures facturantes, C68 informations techniques et contractuelles). Ils sont téléchargés, déchiffrés (AES), analysés puis insérés ; les trous sont détectés et rattrapés ;
   - *gaz* : les consommations, injections et informations contractuelles et techniques sont lues directement via l'API GRDF.
3. **Consulter** (`afficher`, `info`, `lister`) : histogrammes dans le terminal (par défaut les 30 derniers jours, ou 24 h de courbe de charge), bilan d'un site (dernières données, trous détectés).
4. **Supprimer** (`supprimer prm|pce|tout`) : arrêt des services chez Enedis, révocation chez GRDF, puis suppression des données locales.

## Principes de conception

- **Un site = un UUID stable** ; le PRM et le PCE ne sont que des attributs du site.
- **Deux niveaux de stockage** : `registry.db` (correspondances) et une base SQLite par site, où les tables `elec_*` et `gaz_*` cohabitent.
- **Dépendances à sens unique** : les clients d'API ignorent le stockage, `conso-site-db` ne connaît aucune API, et seul `conso-registre` assemble électricité et gaz.
- **Injection plutôt que dépendance** : `GetCodePostal`, défini dans `conso-site-db`, permet de vérifier l'adresse d'un point sans que le cœur dépende d'une API. Chaque extension fournit sa propre implémentation.
- **Ingestion idempotente** : ingérer deux fois les mêmes données ne les duplique pas.

## Démarrage rapide

Prérequis : GHC (`base >= 4.17`) et cabal ; un contrat Enedis tiers (certificats TLS, accès SFTP) et/ou des identifiants GRDF ADICT.

```bash
cabal build all
# renseigner ~/.conso/conso-env.yaml (voir « Configuration »)
cabal run conso-registre -- inscrire prm <PRM> -t CDC -t ENERGIE --nom "Jean Dupont"
cabal run conso-registre -- lister
cabal run conso-registre -- ingerer elec
cabal run conso-registre -- afficher elec energie <UUID>
```

## Configuration

Un seul fichier, `~/.conso/conso-env.yaml`, est lu par tous les packages :

| Nœud | Contenu | Détail |
|------|---------|--------|
| `sge.enedis` | accès SGE : production, homologation, PRM de test | [conso-elec-sge](conso-elec-sge/README.md) |
| `sge.rfiles` | serveur SFTP Enedis et clés de déchiffrement AES | [conso-elec-sge](conso-elec-sge/README.md) |
| `adict.grdf` | accès ADICT : sandbox, production | [conso-gaz-adict](conso-gaz-adict/README.md) |

Les certificats TLS Enedis, `registry.db` et le dossier `sites/` se trouvent dans le même répertoire `~/.conso`.

## Développement

- `cabal build all`, `cabal test` (les tests d'intégration appellent les serveurs réels, voir [`conso-elec-sge/test/README.md`](conso-elec-sge/test/README.md)).
- `conso-elec-sge/cabal.fast.project` pour compiler sans optimisation.
- `hlint` après compilation.
- Conventions destinées aux assistants de code : [`AGENTS.md`](AGENTS.md).

## Licence

LGPL-3.0-or-later ; voir le fichier `LICENSE` de chaque package.
