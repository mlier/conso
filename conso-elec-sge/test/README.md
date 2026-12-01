# Tests de `conso-elec-sge`

Suite hspec `conso-elec-sge-test` : **tests d'intégration** qui appellent les vrais serveurs SGE d'Enedis, en **production** et en **homologation**.

## Principe

- Chaque webservice SGE a un fichier `*Spec.hs` qui envoie des requêtes réelles et vérifie la réponse.
- La configuration vient de `~/.conso/conso-env.yaml` (clé `sge.enedis`) :
  - `production` et `homologation` : `userB2b`, `password`, `contractId`, `key`, `cert`, `url` ;
  - `test` : `pointId` (PRM de test) et les infos client associées.
- Les certificats TLS (`key`, `cert`) sont lus dans `~/.conso/`.
- Les tests de production appellent `wsRequest`, ceux d'homologation `wsRequestTest`.

> **Attention.** Les tests font de vrais appels réseau. Certains tests de commande (souscription, arrêt, modification, renouvellement) ont des effets de bord sur le PRM de test, par exemple `cleanupServices` arrête les services actifs. Ne les lancez pas avec un PRM réel de production que vous voulez conserver.

## Lancer les tests

Depuis `conso-elec-sge/` :

```bash
# Tous les tests
cabal test conso-elec-sge-test --test-show-details=direct

# Compilation rapide (sans optimisation)
cabal test conso-elec-sge-test --project-file=cabal.fast.project --test-show-details=direct

# Un module (par webservice)
cabal test conso-elec-sge-test --test-show-details=direct \
  --test-option=--match --test-option="ConsulterDonneesTechniques"

# Production seule / homologation seule
cabal test conso-elec-sge-test --test-show-details=direct \
  --test-option=--match --test-option="PRODUCTION"
cabal test conso-elec-sge-test --test-show-details=direct \
  --test-option=--match --test-option="HOMOLOGATION"

# Homologation uniquement, tests dont le nom contient ADP
cabal test conso-elec-sge-test --test-show-details=direct \
  --test-option=--match --test-option="ADP" \
  --test-option=--skip  --test-option="PRODUCTION"

# Homologation uniquement, un seul webservice
cabal test conso-elec-sge-test --test-show-details=direct \
  --test-option=--match --test-option="ConsulterDonneesTechniques" \
  --test-option=--skip  --test-option="PRODUCTION"

# Un test précis (texte exact du `it`)
cabal test conso-elec-sge-test --test-show-details=direct \
  --test-option=--match --test-option="ADP-NR1 - Accès aux données d’un point inexistant (SGT401)"

# Exclure des tests
cabal test conso-elec-sge-test --test-show-details=direct \
  --test-option=--skip --test-option="HOMOLOGATION"
```

`--match` filtre sur le chemin complet du test (`Module / describe / it`) : toute sous-chaîne convient, et l'option peut être répétée. Si aucun test ne correspond, la suite passe avec « 0 examples ». Vérifiez le texte du filtre.

Pour combiner des critères : `--match` **inclut**, `--skip` **exclut**. Plusieurs `--match` sont en OU, pas en ET, et un filtre contigu comme `HOMOLOGATION/…/ADP` ne fonctionne pas car les titres contiennent des codes de couleur ANSI. D'où `--match "ADP" --skip "PRODUCTION"` pour « homologation + ADP ». Remplacez `ADP` par `AHC`, `CMD3`…

> Le préfixe `ADP-` est aussi utilisé par `RechercherServicesSouscritsMesuresV10Spec`. Pour ne cibler que `ConsulterDonneesTechniques…`, filtrez par nom de module (deuxième exemple).

## Comprendre un test qui échoue

1. **Lire le message.** hspec affiche le fichier, la ligne et la cause (`predicate failed on: Left (…)`, `expected … but got …`).
2. **Voir la requête et la réponse brutes** avec la variable `CONSO_VERBOSE` :
   ```bash
   CONSO_VERBOSE=1 cabal test conso-elec-sge-test --test-show-details=direct \
     --test-option=--match --test-option="<nom du test>"
   ```
3. **Relire le log complet** : cabal affiche en fin de run le chemin du fichier `…/conso-elec-sge-0.1.0.0-conso-elec-sge-test.log`.
4. **Rejouer la requête à la main** dans un REPL (exemple pour `ConsulterDonneesTechniquesContractuelles`) :
   ```bash
   CONSO_VERBOSE=1 cabal repl lib:conso-elec-sge
   ```
   ```haskell
   import Conso.Fr.Elec.Sge.Sge
   import Conso.Fr.Elec.Sge.ConsulterDonneesTechniquesContractuellesV10 (initTypeTest)
   import Conso.Fr.Elec.Sge.ConsulterDonneesTechniquesContractuellesV10Type (ConsulterDonneesTechniquesContractuellesResponseType)

   req <- initTypeTest "<PRM>" True            -- True = avec autorisation client
   xmlRequestTest req >>= putStrLn             -- XML brut (homologation)
   (wsRequestTest req :: IO (Either (String,String) ConsulterDonneesTechniquesContractuellesResponseType)) >>= print
   ```
   Utilisez `initType`, `xmlRequest` et `wsRequest` pour la production.

### Causes fréquentes

| Symptôme | Cause probable |
|---|---|
| `PARSE_ERROR … Ran out of input (EOF)` | Le serveur a répondu avec un corps vide (homologation indisponible, certificat ou identifiants refusés, URL changée). Voir `CONSO_VERBOSE=1` : `Response :` est vide. |
| Test `pending` avec « Serveur d'homologation inaccessible » | Erreur réseau/TLS rattrapée par `pendingOnNetworkError` : ce n'est pas un échec. |
| `expected: "SGTxxx" but got: "…"` | Mauvais code d'erreur SGE ; le libellé SGE est affiché par `shouldHaveCode`. |
| Erreur au chargement de la config | `~/.conso/conso-env.yaml`, certificats ou section `test` manquants. |
| `0 examples` | Le filtre `--match` ne correspond à aucun test. |

Seules les erreurs réseau/TLS (`HttpException`) sont mises en `pending` ; une réponse vide ou une assertion fausse reste une vraie erreur.

## Structure

```
test/
├── Main.hs        hspec-discover : trouve automatiquement tous les *Spec.hs
├── SpecHelper.hs  helpers partagés (voir ci-dessous)
├── TestData.hs    PRM et dates de référence, regroupés par webservice
└── Conso/Fr/Elec/Sge/
    └── <Webservice>Spec.hs   un fichier par webservice SGE
```

**`SpecHelper.hs`** réexporte `Test.Hspec` et fournit :
- `testPointId`, `testNomClient` : valeurs de la section `test` de la config ;
- `pendingOnNetworkError` : passe un test d'homologation en `pending` si le serveur est injoignable ;
- `shouldHaveCode` : vérifie le code d'erreur SGE d'un `Left` et affiche le libellé en cas d'écart ;
- `cleanupServices` : arrête les services actifs d'un PRM avant un test ;
- `productionC`, `homologationC`, `recevablesC`, `nonRecevablesC` : titres colorés des blocs `describe`.

**`TestData.hs`** : tous les PRM (cas C5 et C1-C4) et plages de dates du jeu de données d'homologation, par webservice. À mettre à jour ici quand Enedis change son catalogue.

**Organisation d'un `*Spec.hs`** :
```
describe PRODUCTION
  describe RECEVABLES        -- ex. "ADP-R1 C5 - …"
  describe NON RECEVABLES    -- ex. "ADP-NR1 - … point inexistant"
describe HOMOLOGATION        -- enveloppé dans pendingOnNetworkError
  describe RECEVABLES
  describe NON RECEVABLES    -- ex. "ADP-NR1 … (SGT401)"
```
Les identifiants (`ADP-R1`, `ADP-NR1`, …) suivent les scénarios du catalogue d'homologation Enedis (ADP = `ConsulterDonneesTechniquesContractuelles`, AHC = `ConsulterMesures`, CMD3 = `ConsulterMesuresDetaillees`…).
Pour les commandes, le code SGT570 (« service déjà actif ») est accepté comme succès (`isRightOrSgt570`).

## Ajouter un test

1. Créer `test/Conso/Fr/Elec/Sge/<Webservice>Spec.hs` avec `module …Spec where` et une valeur `spec :: Spec`.
2. Ajouter le module dans `other-modules` du `test-suite conso-elec-sge-test` de `conso-elec-sge.cabal` (hspec-discover le trouve, mais cabal doit le connaître).
3. Placer les PRM et dates dans `TestData.hs`.
4. Suivre l'organisation PRODUCTION / HOMOLOGATION × RECEVABLES / NON RECEVABLES.
