# Consommation électrique via les webservices SGE d'Enedis

Client SOAP pour les webservices Enedis SGE (Système de Gestion des Échanges). Ce client fournit une interface en ligne de commande (CLI) avec affichage TUI (Text user interface). Ce client permet d'obtenir tous les types de données de consommation des points de consommation d'électricité gérés par Enedis.

Le paquet contient :

| Composant | Rôle |
|-----------|------|
| bibliothèque `conso-elec-sge` | client SOAP des webservices SGE (`src/`) et gestion des fichiers Rxx (`Rfiles/`) |
| `conso-elec-sge` | CLI + TUI des webservices (`app/`) |
| `manage-rfiles` | téléchargement SFTP et déchiffrement des fichiers Rxx (`app-rfiles/`) |
| `conso-elec-sge-test` | tests d'intégration hspec (voir [`test/README.md`](test/README.md)) |

## Prérequis

- GHC compatible `base >= 4.17` (GHC 9.4+), cabal
- Un contrat Enedis Tiers et donc les certificats TLS client Enedis (`.pem`) déposés dans `~/.conso/`
- Accès réseau aux URLs SGE Enedis (production et/ou homologation)
- Pour `manage-rfiles` : un accès SFTP aux fichiers Enedis et la commande système `unzip`

## Build

```bash
cabal build exe:conso-elec-sge     # CLI principale
cabal build exe:manage-rfiles      # Utilitaire de déchiffrement/chargement R-files
cabal test conso-elec-sge-test     # Suite de tests hspec
```

Compilation rapide (sans optimisation, pour le développement) :

```bash
cabal build all --project-file=cabal.fast.project
```

Après compilation, vérifier le code avec `hlint src app app-rfiles`.

## Configuration

Fichier `~/.conso/conso-env.yaml` :

```yaml
sge:
  enedis:
    production:
      userB2b:    "mon_utilisateur"
      password:   "mon_mot_de_passe"
      contractId: "mon_contrat"
      key:        "cle.pem"          # relatif à ~/.conso/
      cert:       "cert.pem"
      url:        "https://..."
    homologation:
      userB2b:    "..."
      password:   "..."
      contractId: "..."
      key:        "cle-homo.pem"
      cert:       "cert-homo.pem"
      url:        "https://..."
    test:
      pointId:                          "14xxxxxxxxxxxxxx"
      nomClientFinalOuDenominationSociale: "..."
      numeroEtNomVoie:                  "..."
      codePostal:                       "xxxxx"
      codeInseeCommune:                 "xxxxx"
```

Pour `manage-rfiles`, ajouter le nœud `rfiles:` (voir [Fichiers Rxx](#fichiers-rxx--manage-rfiles)).

## Utilisation

```bash
cabal run conso-elec-sge -- <commande> [options]
```

Options globales disponibles sur toutes les commandes :

| Option | Description |
|--------|-------------|
| `--xml` | Affiche la réponse XML brute du webservice |
| `--raw` | Affiche la réponse Haskell non formatée (pPrint) |
| `CONSO_VERBOSE=1` | Active les logs de requête/réponse HTTP |

Sans `--xml` ni `--raw`, la réponse est affichée dans un TUI Brick scrollable (↑/↓, q/Esc pour quitter).

---

## Commandes

### Consultation d'un point

#### `info` — Données techniques et contractuelles (ConsulterDonneesTechniquesContractuellesV10)

```bash
conso-elec-sge info --point <PRM> [--autorisation]
```

| Option | Description |
|--------|-------------|
| `-p`, `--point PRM` | Identifiant PRM du point |
| `-a`, `--autorisation` | Inclure les données contractuelles (nécessite l'accord client) |

#### `recherche` — Recherche de points par critères (RechercherPointV20)

```bash
conso-elec-sge recherche [--voie TEXTE] [--code-postal XXXXX] [--commune XXXXX] [...]
```

| Option | Description |
|--------|-------------|
| `--voie TEXTE` | Numéro et nom de voie |
| `--escalier TEXTE` | Escalier / étage / appartement |
| `--batiment TEXTE` | Bâtiment |
| `--lieu-dit TEXTE` | Lieu-dit |
| `-c`, `--code-postal CPPPP` | Code postal |
| `-i`, `--commune XXXXX` | Code INSEE commune |
| `--siret SIRET` | Numéro SIRET |
| `--matricule TEXTE` | Matricule ou numéro de série |
| `--domaine BTINF\|BTSUP\|HTA\|HTB` | Domaine de tension |
| `--nom TEXTE` | Nom du client final |
| `--categorie PRO\|RES` | Catégorie client |
| `-r`, `--hors-perimetre` | Rechercher hors périmètre |

---

### Mesures (accès direct)

#### `mesures` — Mesures mensuelles (ConsulterMesuresV11)

```bash
conso-elec-sge mesures --point <PRM>
```

#### `mesuresdetail` — Mesures détaillées (ConsulterMesuresDetailleesV3)

```bash
conso-elec-sge mesuresdetail <courbe|pmax|energie|index> --point <PRM> \
    --debut YYYY-MM-DD --fin YYYY-MM-DD [options]
```

Options communes :

| Option | Description |
|--------|-------------|
| `-p`, `--point PRM` | Identifiant PRM |
| `--debut YYYY-MM-DD` | Date de début (incluse) |
| `--fin YYYY-MM-DD` | Date de fin (exclue) |
| `--sens INJECTION\|SOUTIRAGE` | Sens (défaut : SOUTIRAGE) |
| `--autorisation ACCORD_CLIENT\|SERVICE_ACCES\|EST_TITULAIRE` | Cadre d'accès (défaut : ACCORD_CLIENT) |
| `--corrigees` | Mesures corrigées |

Sous-commandes :

| Sous-commande | Grandeurs | Option supplémentaire |
|--------------|-----------|----------------------|
| `courbe` | `PA\|PRI\|PRC\|E\|TOUT` | |
| `pmax` | `PMA\|TOUT` | `--pas P1D\|P1M` (défaut : P1D) |
| `energie` | `EA\|ERC\|ERI` | |
| `index` | `EA\|ER\|ERC\|ERI\|DD\|DE\|DQ\|PMA\|TF\|TOUT` | |

---

### M023 — Demande de publication de fichiers

#### `m023 fines` — Flux R63–R66 (DemandePublicationMesuresFinesM23V10)

```bash
conso-elec-sge m023 fines -p <PRM> [-p <PRM2> ...] \
    --type COURBES|INDEX|ENERGIE|PMAX \
    --debut YYYY-MM-DD [--fin YYYY-MM-DD] \
    [--corrigees|--brutes] [--sens ...] [--cadre ...]
```

#### `m023 facturantes` — Flux R67 (DemandePublicationMesuresFacturantesM23V10)

```bash
conso-elec-sge m023 facturantes -p <PRM> [-p <PRM2> ...] \
    --debut YYYY-MM-DD [--fin YYYY-MM-DD] \
    [--sens ...] [--cadre ...]
```

#### `m023 itc` — Flux C68 (DemandePublicationInformationsTechniquesContractuellesM23V10)

```bash
conso-elec-sge m023 itc -p <PRM> [-p <PRM2> ...] [--sens ...] [--cadre ...]
```

---

### Services AccèsDonnées R6x (API v26+)

#### `lister` — Lister les services d'accès (RechercherServicesAccesDonneesV10)

```bash
conso-elec-sge lister --point <PRM>
```

#### `declarer` — Ouvrir un accès (CommanderServicesAccesDonneesV10)

```bash
conso-elec-sge declarer --point <PRM> --type CDC|IDX|ENERGIE|PMAX \
    [--sens ...] [--duree JOURS | --date-fin YYYY-MM-DD] \
    [--nom NOM | --denomination DENOM] \
    [--periodicite P1D|P7D|P1M]
```

`--periodicite` active le dépôt automatique sur SFTP. Sans cet argument : accès consultation uniquement.

#### `modifier` — Modifier les options (CommanderModificationOptionsServicesAccesDonneesV10)

```bash
conso-elec-sge modifier --point <PRM> --service <ID> \
    [--ajouter P1D|P7D|P1M] [--supprimer P1D|P7D|P1M] \
    [--corrigees|--non-corrigees]
```

#### `renouveler` — Renouveler un service (CommanderRenouvellementServicesAccesDonneesV10)

```bash
conso-elec-sge renouveler --point <PRM> --service <ID> [-s <ID2> ...] \
    [--duree JOURS | --date-fin YYYY-MM-DD] \
    [--nom NOM | --denomination DENOM]
```

#### `arreter` — Arrêter un service (CommanderArretServicesAccesDonneesV10)

```bash
conso-elec-sge arreter --point <PRM> --service <ID> [-s <ID2> ...]
```

---

### API antérieure à v26 (obsolète)

| Commande | Webservice |
|----------|-----------|
| `old-services` | RechercherServicesSouscritsMesuresV10 |
| `old-acces` | CommanderAccesDonneesMesuresV10 |
| `old-collecte` | CommanderCollectePublicationMesuresV30 |
| `old-arret` | CommanderArretServiceSouscritMesuresV10 |

---

## Fichiers Rxx — `manage-rfiles`

Les demandes `m023` et les services d'accès avec `--periodicite` font déposer par Enedis des fichiers chiffrés (`.zip`, comptes rendus `_CR_*.json`) sur un serveur SFTP. `manage-rfiles` les liste, les télécharge et les déchiffre. Les fichiers obtenus (JSON R63–R67, C68) sont ensuite ingérés par `conso-site-db-elec` :

```
m023 / declarer  →  SFTP Enedis  →  manage-rfiles load  →  manage-rfiles decrypt  →  conso-site-db-elec
```

### Configuration (`sge.rfiles` dans `~/.conso/conso-env.yaml`)

```yaml
sge:
  rfiles:
    server:
      server:     "sftp.exemple.fr"
      port:       22
      login:      "mon_login"
      keyFile:    "~/.ssh/id_ed25519"    # clé SSH (clé publique attendue dans <keyFile>.pub)
      passphrase: ""
      password:   "..."                  # si pas de clé (sinon omettre)
      knownHosts: "~/.ssh/known_hosts"
      remoteDir:  "c5"                   # répertoire source sur le serveur (défaut : racine)
      archiveDir: "archive"              # destination de --archive, sur le serveur
    local:
      dir: "~/.conso/rfiles"             # destination locale des téléchargements
    decrypt:
      zipAes128Key:     "<32 caractères hexa>"
      zipAes128IV:      "<32 caractères hexa>"
      zipAes256Key:     "<64 caractères hexa>"
      zipAesSwitchDate: "YYYYMMDD"       # bascule AES-128 → AES-256
```

Authentification SFTP : clé SSH (`keyFile`), sinon mot de passe (`password`).

### Commandes

```bash
cabal run manage-rfiles -- <commande> [options]
```

| Commande | Description |
|----------|-------------|
| `ls` | Liste le répertoire racine du serveur (un niveau) |
| `list [-v] [-j N\|tous]` | Liste les `.zip` (et `_CR_*.json`) disponibles, récursivement ; `-v` : taille et date ; `-j` : moins de N jours (défaut 1) |
| `load [-d DIR] [--archive\|--remove] [-j N\|tous]` | Télécharge dans `local.dir` (ou `DIR`) en conservant l'arborescence ; `--archive` déplace le fichier distant vers `archiveDir`, `--remove` le supprime après vérification de la taille |
| `decrypt [-d DIR]` | Déchiffre et extrait les `.zip` locaux de `DIR` (défaut : `local.dir`) |

### Déchiffrement

- Fichiers dont la date (`YYYYMMDD` dans le nom) est antérieure à `zipAesSwitchDate` : **AES-128-CBC**, IV statique `zipAes128IV`. Les suivants : **AES-256-CBC**, IV dans les 16 premiers octets du fichier. Sans `zipAesSwitchDate` : tout en AES-128.
- Les fichiers situés sous un répertoire `fluxr` (publication périodique) sont toujours en AES-256.
- Le déchiffrement se fait **en place** (le `.zip` chiffré est remplacé), puis `unzip` extrait le contenu. Les ZIP imbriqués (chiffrés ou non) sont traités, jusqu'à trois niveaux.
- Les comptes rendus `_CR_*.json` chiffrés sont déchiffrés ; ceux déjà en clair sont ignorés.

## Utilisation comme bibliothèque

Les modules de `src/Conso/Fr/Elec/Sge/` sont utilisables directement (c'est ce que fait `conso-site-db-elec`).

- Chaque webservice a un module `MonServiceVN.hs` (`initType` / `initTypeTest` construisent la requête) et un module `MonServiceVNType.hs` (types générés depuis le XSD).
- `Sge.hs` : `wsRequest` / `xmlRequest` (production) et `wsRequestTest` / `xmlRequestTest` (homologation). `wsRequest*` renvoie `Either (code, libellé) réponse` : `SGT200` = succès, tout autre code SGT est une erreur.
- Le CLI n'interroge que la **production**. L'homologation est accessible par les tests et par `cabal repl lib:conso-elec-sge` (voir `test/README.md`).
- `Rfiles/LoadRFiles.hs` (SFTP) et `Rfiles/DecryptRFiles.hs` (AES) sont la bibliothèque de `manage-rfiles`.

## Structure du dépôt

```
src/   bibliothèque : Sge.hs, un module par webservice, Rfiles/
app/   CLI conso-elec-sge : Main.hs (options) et Display/ (affichage TUI Brick)
app-rfiles/   CLI manage-rfiles
test/  tests hspec (voir test/README.md)
```

## Exemples

```bash
# Infos techniques et contractuelles d'un point
cabal run conso-elec-sge -- info -p 14xxxxxxxxxxxxxx --autorisation

# Courbe de charge sur 7 jours (XML brut)
cabal run conso-elec-sge -- mesuresdetail courbe -p 14xxxxxxxxxxxxxx \
    -g PA --debut 2025-01-01 --fin 2025-01-08 --xml

# Demande M023 pour deux PRM
cabal run conso-elec-sge -- m023 fines -p 14xxx -p 14yyy \
    --type COURBES --debut 2025-01-01 --fin 2025-02-01

# Ouvrir un accès R6x avec publication quotidienne
cabal run conso-elec-sge -- declarer -p 14xxxxxxxxxxxxxx \
    --type CDC --duree 364 --periodicite P1D --nom "Jean Dupont"

# Mode verbose (logs HTTP)
CONSO_VERBOSE=1 cabal run conso-elec-sge -- lister -p 14xxxxxxxxxxxxxx

# Fichiers Rxx : lister, télécharger puis déchiffrer ceux des 7 derniers jours
cabal run manage-rfiles -- list -v -j 7
cabal run manage-rfiles -- load -j 7 --archive
cabal run manage-rfiles -- decrypt
```
