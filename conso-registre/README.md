# Conso registre

Exécutable CLI principal du monorepo. Assemble les commandes des deux extensions (élec + gaz) en un outil unifié pour inscrire des sites, ingérer des données et gérer le registre.

## Build

```bash
cabal build exe:conso-registre
```

## Utilisation

```bash
cabal run conso-registre -- [OPTIONS GLOBALES] <COMMANDE>
```

Options globales :

| Option | Description |
|--------|-------------|
| `--config-dir DIR` | Répertoire de configuration (défaut : `~/.conso`) |
| `--sandbox` | Utiliser serveurs sandbox/homologation (défaut : production) |
| `-v`, `--verbose` | Afficher le détail des appels API |

Les options globales se placent **avant** la commande (`conso-registre --sandbox inscrire …`).

## Stockage

Tout est sous le répertoire de configuration (`~/.conso` par défaut) :

| Chemin | Contenu |
|--------|---------|
| `conso-env.yaml` | Configuration des API (SGE, ADICT, SFTP Rfiles) |
| `registry.db` | Registre central : correspondance PRM / PCE → UUID de site |
| `sites/<xx>/<yy>/<uuid>.db` | Base SQLite des données d'un site (élec et/ou gaz), répartie en sous-dossiers selon les 4 premiers caractères de l'UUID |

---

## Commandes

### `lister` — Lister les sites inscrits

```bash
conso-registre lister [--par uuid|prm|pce|date] [--chercher TERME]
```

Affiche la table `UUID | PRM | PCE` de tous les sites du registre.

| Option | Description |
|--------|-------------|
| `--par CHAMP` | Tri : `uuid`, `prm`, `pce` ou `date` (défaut : `date`) |
| `--chercher TERME` | Ne garder que les sites dont l'UUID, le PRM ou le PCE contient `TERME` (insensible à la casse) |

---

### `inscrire` — Inscrire un PRM ou un PCE

#### `inscrire prm PRM` — Inscrire un point électricité (Enedis SGE)

```bash
conso-registre inscrire prm <PRM> \
    --type CDC|IDX|ENERGIE|PMAX [-t ...] \
    (--nom NOM | --denomination RAISON_SOCIALE) \
    [--pce PCE [--force]] \
    [--site UUID [--force]]
```

| Option | Description |
|--------|-------------|
| `-t`, `--type TYPE` (requis, répétable) | Types de flux : `CDC`, `IDX`, `ENERGIE`, `PMAX` |
| `--nom NOM` | Personne physique (exclusif avec `--denomination`) |
| `--denomination TEXT` | Personne morale |
| `--pce PCE` | Rattacher au site du PCE existant |
| `--site UUID` | Rattacher au site par UUID |
| `--force` | Ignorer la vérification de cohérence code postal |

#### `inscrire pce PCE` — Inscrire un point gaz (GRDF ADICT)

```bash
conso-registre inscrire pce <PCE> \
    --cp CODE_POSTAL \
    (--nom NOM | --denomination RAISON_SOCIALE) \
    [--email EMAIL] \
    [--avec-injections] \
    [--prm PRM [--force]] \
    [--site UUID [--force]]
```

| Option | Description |
|--------|-------------|
| `--cp CODE_POSTAL` (requis) | Code postal du site |
| `--nom NOM` | Personne physique |
| `--denomination TEXT` | Personne morale |
| `--email EMAIL` | Email de contact |
| `--avec-injections` | Inclure le périmètre injections gaz dans le droit d'accès |
| `--prm PRM` | Rattacher au site du PRM existant |
| `--site UUID` | Rattacher au site par UUID |
| `--force` | Ignorer la vérification de cohérence code postal |

---

### `ingerer` — Ingérer les données depuis les APIs

#### `ingerer elec` — Données Enedis (fichiers R6x/C68/NASS depuis le SFTP)

```bash
conso-registre ingerer elec \
    [--prm PRM [--prm PRM ...]] \
    [--jours N] [--archive | --supprimer]
```

| Option | Description |
|--------|-------------|
| `--prm PRM` (répétable) | Filtrer sur ce(s) PRM uniquement (défaut : tous) |
| `--jours N` | Ne traiter que les fichiers des N derniers jours (défaut : tous) |
| `--archive` | Archiver les fichiers sur le serveur SFTP après téléchargement |
| `--supprimer` | Supprimer les fichiers du serveur SFTP après téléchargement |

Sans `--archive` ni `--supprimer`, les fichiers sont conservés sur le serveur.

#### `ingerer gaz` — Données GRDF ADICT

```bash
conso-registre ingerer gaz \
    [--pce PCE [--pce PCE ...]]
```

| Option | Description |
|--------|-------------|
| `--pce PCE` (répétable) | Filtrer sur ce(s) PCE uniquement (défaut : tous) |

---

### `supprimer` — Supprimer un PRM, un PCE ou un site complet

#### `supprimer prm UUID` — Arrêt SGE + suppression données électricité

```bash
conso-registre supprimer prm 550e8400-e29b-41d4-a716-446655440000
```

#### `supprimer pce UUID` — Révocation ADICT + suppression données gaz

```bash
conso-registre supprimer pce 550e8400-e29b-41d4-a716-446655440000
```

#### `supprimer tout UUID` — Suppression complète du site

```bash
conso-registre supprimer tout 550e8400-e29b-41d4-a716-446655440000
```

Arrête le service SGE si un PRM est présent, supprime le fichier `.db` et l'entrée du registre.

---

### `info` — Bilan d'un site (lecture seule)

```bash
conso-registre info <UUID>
```

Affiche, sans appeler d'API :
- le PRM, le PCE et la date de création du site ;
- pour l'électricité : informations C68, dates des dernières courbes (R63), index (R64), énergies (R65) et Pmax (R66), trous détectés, arrêts de service ;
- pour le gaz : informations contractuelles et techniques, dates des dernières consommations publiées, informatives et injections, trous de consommation sur 3 ans.

---

### `afficher` — Histogrammes dans le terminal

```bash
conso-registre afficher elec <energie|courbe|pmax|index> UUID [--debut AAAA-MM-JJ --fin AAAA-MM-JJ] [--par GRANULARITE]
conso-registre afficher gaz  <conso|conso-info|injection> UUID [--debut AAAA-MM-JJ --fin AAAA-MM-JJ] [--par GRANULARITE]
```

| Sous-commande | Données |
|---------------|---------|
| `elec energie` | Énergies quotidiennes (Wh) |
| `elec courbe` | Courbe de charge agrégée (Wh) |
| `elec pmax` | Puissance maximale (VA) |
| `elec index` | Index : delta entre relevés (Wh) |
| `gaz conso` | Consommations publiées (kWh) |
| `gaz conso-info` | Consommations informatives (kWh) |
| `gaz injection` | Injections (kWh) |

| Option | Description |
|--------|-------------|
| `--debut DATE`, `--fin DATE` | Période, format `YYYY-MM-DD` ; à indiquer ensemble, ou aucun des deux |
| `--par GRANULARITE` | `5min`, `10min`, `15min`, `30min`, `heure`, `jour`, `semaine`, `mois`, `an` (défaut : `mois` avec dates, sinon voir ci-dessous) |

**Sans dates**, la commande affiche les dernières données **présentes en base** (et non celles qui précèdent la date du jour, car Enedis et GRDF publient avec du retard) :

| Données | Fenêtre par défaut | Granularité par défaut |
|---------|--------------------|------------------------|
| `elec energie`, `elec pmax`, `elec index`, `gaz …` | 30 derniers jours (jusqu'à la dernière date disponible) | `jour` |
| `elec courbe` | 24 h se terminant à la dernière horodate (48 points) | `30min` |

`--par` reste utilisable sans dates (il change la granularité sur la même fenêtre). Sans aucune donnée en base, la commande affiche « (aucune donnée) ».

Pour le gaz, les granularités inférieures au jour sont ramenées à `jour`, et `semaine` à `mois`.

---

## Exemples

```bash
# Lister les sites
cabal run conso-registre -- lister

# Inscrire un PRM avec courbe de charge et index (personne physique)
cabal run conso-registre -- inscrire prm 14xxxxxxxxxxxxxx \
    -t CDC -t IDX --nom "Jean Dupont"

# Inscrire un PCE rattaché au PRM existant (homologation)
cabal run conso-registre -- --sandbox inscrire pce 14yyyyyyyyyyyyyy \
    --cp 75001 --nom "Jean Dupont" --prm 14xxxxxxxxxxxxxx --avec-injections

# Ingérer toutes les données élec
cabal run conso-registre -- ingerer elec

# Ingérer les fichiers des 7 derniers jours et les archiver sur le serveur
cabal run conso-registre -- ingerer elec --jours 7 --archive

# Bilan d'un site
cabal run conso-registre -- info 550e8400-e29b-41d4-a716-446655440000

# Pmax des 30 derniers jours disponibles, courbe des dernières 24 h
cabal run conso-registre -- afficher elec pmax 550e8400-e29b-41d4-a716-446655440000
cabal run conso-registre -- afficher elec courbe 550e8400-e29b-41d4-a716-446655440000

# Courbe de charge d'un site, par jour
cabal run conso-registre -- afficher elec courbe 550e8400-e29b-41d4-a716-446655440000 \
    --debut 2025-01-01 --fin 2025-02-01 --par jour

# Sites dont le PRM ou le PCE contient « 1234 », triés par PRM
cabal run conso-registre -- lister --chercher 1234 --par prm

# Ingérer gaz pour deux PCE spécifiques
cabal run conso-registre -- ingerer gaz --pce 14yyy --pce 14zzz

# Supprimer un site complet
cabal run conso-registre -- supprimer tout 550e8400-e29b-41d4-a716-446655440000
```
