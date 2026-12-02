# conso-site-db-elec

Bibliothèque Haskell : stockage, ingestion, analyse et export des données électricité Enedis (flux M023/R6X/C68/NASS) dans des bases SQLite par PRM.

Aucun exécutable — consommée par `conso-registre`.

## Build

```bash
cabal build conso-site-db-elec
```

## Flux supportés

| Code | Données | Table SQLite |
|------|---------|--------------|
| R63 / R63A / R63B | Courbes de charge (PA, PRI, PRC, E) | `elec_curve_points` |
| R64 / R64A / R64B | Index compteur | `elec_index_values` |
| R65 | Énergies quotidiennes | `elec_daily_energy` |
| R66 / R66B | Puissances maximales (Pmax) | `elec_daily_pmax` |
| R67 | Mesures facturantes | `elec_billing_measures` |
| C68 | Informations techniques et contractuelles | `elec_prm_info` + 3 tables |
| NASS | Arrêts de services souscrits | `elec_service_arrets` |

## Architecture en couches

```
Types (Common, Header, R63–R67, C68, Nass)
    ↓
Storage (Connection, Migration, Insert, Query, Gaps, Delete)
    ↓
Ingestion (Parser, Batch, FromRfiles, GapFill)
    ↓
Analysis (Aggregate, Compare, Anomaly) / Export (CSV, JSON)
    ↓
Orchestration (Adresse, Inscription, Backfill, Ingerer) / Cli
    ↓
SiteDB (façade publique)
```

## Fonctions publiques clés

### Connexion

```haskell
openSiteDbElec :: FilePath -> SiteId -> IO Connection
-- Ouvre (ou crée) la base SQLite d'un site et applique le schéma
```

### Parsing

```haskell
parseFluxRxx :: CodeFlux -> ByteString -> Either Text FluxRxx
-- Point d'entrée unique pour parser un fichier JSON Enedis
```

### Ingestion

```haskell
ingestFile :: (PrmId -> IO Connection) -> CodeFlux -> Maybe Text -> ByteString -> IO [IngestResult]
-- Ingère un fichier ; un IngestResult (Ok/Skip/Err) par PRM

ingestBatch :: (PrmId -> IO Connection) -> [(CodeFlux, Maybe Text, ByteString)] -> IO [IngestResult]
-- Ingère un lot ; transactions isolées par PRM

ingestDirectory :: FilePath -> FilePath -> FilePath -> IO [IngestDirResult]
-- Ingère tous les .json d'un répertoire (détecte CodeFlux automatiquement)
```

### Requêtes

```haskell
queryCurvePoints     :: Connection -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO [CurveRow]
queryIndexValues     :: Connection -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO [IndexRow]
queryDailyEnergy     :: Connection -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO [EnergyRow]
queryDailyPmax       :: Connection -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO [PmaxRow]
queryBillingMeasures :: Connection -> Maybe Text -> Maybe Text -> Maybe Text -> Maybe Text -> IO [BillingRow]
queryLatestPrmInfo   :: Connection -> IO (Maybe PrmInfoRow)
queryServiceArrets   :: Connection -> Maybe Text -> Maybe Text -> Maybe Text -> IO [ServiceArretRow]
```

### Adresse

```haskell
codePostalPrm :: Bool -> Bool -> GetCodePostal
-- Interroge SGE (ConsulterDonneesTechniquesContractuellesV10) pour obtenir le code postal
```

## Schéma SQLite

Tables principales (schéma v1, immuable) :

| Table | Clé unique | Mode insertion |
|-------|-----------|---------------|
| `elec_ingestion_log` | — | INSERT |
| `elec_curve_points` | `(etape, grandeur, horodate, pas)` | INSERT OR REPLACE |
| `elec_index_values` | — | INSERT |
| `elec_daily_energy` | `(grandeur, date)` | INSERT OR REPLACE |
| `elec_daily_pmax` | `(grandeur, horodate)` | INSERT OR REPLACE |
| `elec_billing_measures` | — | INSERT |
| `elec_prm_info` | — | INSERT (si changement) |
| `elec_service_arrets` | `(type, segment, dates)` | INSERT OR IGNORE |
| `elec_backfill_log` | — | INSERT |

## Export

```haskell
exportCurveCSV  :: Connection -> FilePath -> Maybe Text -> Maybe Text -> Maybe Text -> IO ()
-- Séparateur ';' (norme française Excel)

exportCurveJSON :: Connection -> Maybe Text -> Maybe Text -> Maybe Text -> IO LBS.ByteString
```

## Règles d'ingestion

- **Publications récurrentes** (R63A/B, R64A/B, R66B) : `INSERT OR REPLACE` sur la clé unique ; la dernière version reçue fait foi.
- **R67** (statuts Initial / Annulé / Rectificatif) : toutes les versions sont conservées, le filtrage se fait à la lecture.
- **R64** : la hiérarchie contexte → grandeur → calendrier → classe temporelle → valeur est aplatie en une ligne par valeur (cadran totalisateur : `is_totalisateur = 1`).
- Dates en ISO 8601 (`2022-01-01T15:30:00`, TEXT) ; une transaction par PRM et par fichier ; erreurs remontées via `Either`.

## Faire évoluer le schéma (nouvelle version d'un flux Enedis)

1. Ajouter le champ au type Haskell (`Maybe`, pour la rétrocompatibilité) et à son `FromJSON`.
2. Ajouter une **nouvelle migration** dans `Storage/Migration.hs` et incrémenter `currentSchemaVersion` : `ALTER TABLE … ADD COLUMN …`, puis mise à jour de `schema_version`. Ne jamais modifier une migration publiée.
3. Mettre à jour `Storage/Insert.hs` et `Storage/Query.hs`.
4. Tester sur une base vierge (0 → N) et sur une base existante (N-1 → N).

Pour une restructuration lourde : `RENAME TO _old` → `CREATE TABLE` → `INSERT … SELECT` → `DROP TABLE _old`.

## Références Enedis

| Fichier | Version | Flux |
|---------|---------|------|
| `Enedis_SGE_JSON_0510_Flux_R63_v1_2_0.json` | 1.2.0 | R63 |
| `Enedis_SGE_JSON_0511_Flux_R64_v1_2_1.json` | 1.2.1 | R64 |
| `Enedis_SGE_JSON_0512_Flux_R65_v1_2_0.json` | 1.2.0 | R65 |
| `Enedis_SGE_JSON_0513_Flux_R66_v1_2_0.json` | 1.2.0 | R66 |
| `Enedis_SGE_JSON_0515_Flux_R67_v1_3_0.json` | 1.3.0 | R67 |
| `Enedis_SGE_JSON_0514_Flux_C68_v1_2_0.json` | 1.2.0 | C68 |
| `Enedis_SGE_JSON_0532_Flux_R63X_v1_1_0.json` | 1.1.0 | R63A/R63B |
| `Enedis_SGE_JSON_0533_Flux_R64X_v1_1_0.json` | 1.1.0 | R64A/R64B |
| `Enedis_SGE_JSON_0534_Flux_R66X_v1_1_0.json` | 1.1.0 | R66B |

Guides : `Enedis_SGE_GUI_0503_Flux_R6X_v1_5_2.pdf` (R63–R67), `Enedis_SGE_GUI_0504_Flux_C68_v1_2_0.pdf` (C68).

## Documentation de conception

Le plan initial (types, schéma, migrations, requêtage, consolidation) est conservé comme référence historique dans [`documentation/plan_enedis_storage.md`](documentation/plan_enedis_storage.md).
