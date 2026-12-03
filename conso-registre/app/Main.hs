{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Exception (catch, SomeException, displayException, bracket)
import Data.Maybe (fromMaybe, isNothing)
import Data.Time
  ( Day, UTCTime, getCurrentTime, utctDay, addDays
  , parseTimeM, formatTime, defaultTimeLocale, showGregorian )
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds, posixSecondsToUTCTime)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.UUID as UUID
import Database.SQLite.Simple (Connection, close)
import Options.Applicative
import System.Directory (getHomeDirectory)
import System.FilePath ((</>))

import Data.List (sortOn)
import Conso.Fr.SiteDB.Types (SiteId(..), SiteRef(..), Prm(..), Pce(..))
import Conso.Fr.SiteDB.Registry (withRegistry)
import Conso.Fr.SiteDB.Registry.Operations (listSites, lookupBySiteId)
import Conso.Fr.SiteDB.Orchestration.Desinscription
  ( DesinscriptionCallbacks(..), supprimerSite )

import Conso.Fr.Elec.SiteDB.Orchestration.Adresse (codePostalPrm, arreterServicesSge)
import Conso.Fr.Elec.SiteDB.Storage.Connection (openSiteDbElec)
import Conso.Fr.Elec.SiteDB.Storage.Query
  ( derniereHorodateCourbe, derniereHorodateIndex, derniereDateEnergie, derniereDatePmax )
import Conso.Fr.Elec.SiteDB.Storage.Delete (deleteElecData)
import Conso.Fr.Elec.SiteDB.Cli
  ( ElecCommand(..), ElecCommandResult(..), ElecRattachement(..)
  , elecInscrirePrmParser, elecSupprimerPrmParser, elecIngererParser
  , runElecCommand )
import Conso.Fr.Elec.SiteDB.Orchestration.Ingerer (infoElecPrm)
import qualified Conso.Fr.Elec.SiteDB.Analysis.Aggregate as ElecAgg

import Conso.Fr.Gaz.SiteDB.Orchestration.Adresse (codePostalPce)
import Conso.Fr.Gaz.SiteDB.Storage.Connection (openSiteDbGaz)
import Conso.Fr.Gaz.SiteDB.Storage.Delete (deleteGazData)
import Conso.Fr.Gaz.SiteDB.Cli
  ( GazCommand(..), GazCommandResult(..), initSession
  , gazInscrirePceParser, gazSupprimerPceParser, gazIngererParser, runGazCommand )
import Conso.Fr.Gaz.SiteDB.Storage.Query
  ( derniereDate, derniereInfosContractuelles, derniereInfosTechniques, detectionTrousContinu )
import qualified Conso.Fr.Gaz.SiteDB.Analysis.Aggregate as GazAgg

import Display
  ( afficherResultat, afficherSites, afficherDesinscription
  , afficherIngererGaz, afficherIngererElec
  , GazInfoBilan(..), afficherInfoSite )
import Display.Histogram (barChart)


-- ---------------------------------------------------------------------------
-- Types de commandes

data GlobalOpts = GlobalOpts
  { optConfigDir :: Maybe FilePath
  , optSandbox   :: Bool
  , optVerbose   :: Bool
  , optCommand   :: Command
  }

data TriSites = TriDate | TriUuid | TriPrm | TriPce

data ListerOpts = ListerOpts
  { loTri      :: TriSites
  , loChercher :: Maybe Text
  }

data Command
  = CmdLister ListerOpts
  | CmdElec ElecCommand
  | CmdGaz  GazCommand
  | CmdSupprimerTout SiteId
  | CmdAffiche AfficheCommand
  | CmdInfoSite SiteId

data Periode = Par5Min | Par10Min | Par15Min | Par30Min | ParHeure
             | ParJour | ParSemaine | ParMois | ParAn

data ElecSousType = ElecEnergie | ElecCourbe | ElecPmax | ElecIndex
data GazSousType  = GazConso | GazConsoInfo | GazInjection

data AfficheCommand
  = AfficheElec ElecSousType SiteId (Maybe Periode) (Maybe Text) (Maybe Text)
  | AfficheGaz  GazSousType  SiteId (Maybe Periode) (Maybe Text) (Maybe Text)


-- ---------------------------------------------------------------------------
-- Main

main :: IO ()
main = do
  opts <- execParser (info (globalParser <**> helper) (progDesc "Registre des sites de consommation"))
  home <- getHomeDirectory
  let configDir = fromMaybe (home </> ".conso") (optConfigDir opts)
      prod      = not (optSandbox opts)
      verbose   = optVerbose opts
      siteDbDir = configDir </> "sites"
  runCommand configDir prod verbose siteDbDir (optCommand opts)
    `catch` \e -> putStrLn $ "Erreur : " <> displayException (e :: SomeException)


filtrerSites :: Text -> [SiteRef] -> [SiteRef]
filtrerSites terme = filter matches
  where
    t = T.toLower terme
    matches sr =
      let (SiteId uuid) = srSiteId sr
      in any (T.isInfixOf t . T.toLower)
           [ T.pack (UUID.toString uuid)
           , maybe "" (\(Prm x) -> x) (srPrm sr)
           , maybe "" (\(Pce x) -> x) (srPce sr)
           ]

trierSites :: TriSites -> [SiteRef] -> [SiteRef]
trierSites TriDate = id
trierSites TriUuid = sortOn (\sr -> let (SiteId u) = srSiteId sr in T.pack (UUID.toString u))
trierSites TriPrm  = sortOn (maybe "" (\(Prm x) -> x) . srPrm)
trierSites TriPce  = sortOn (maybe "" (\(Pce x) -> x) . srPce)

runCommand :: FilePath -> Bool -> Bool -> FilePath -> Command -> IO ()
runCommand configDir _ _ _ (CmdLister opts) =
  withRegistry configDir $ \conn -> do
    sites <- listSites conn
    let filtrés = maybe sites (`filtrerSites` sites) (loChercher opts)
        triés   = trierSites (loTri opts) filtrés
    afficherSites triés

runCommand configDir prod verbose siteDbDir (CmdElec cmd) = do
  mSession <- case cmd of
    ElecInscrirePrm _ (Just (ERPce _ _))  -> Just <$> initSession prod False False
    ElecInscrirePrm _ (Just (ERSite _ _)) -> Just <$> initSession prod False False
    _                                      -> return Nothing
  let mGetCpPce = fmap codePostalPce mSession
  withRegistry configDir $ \conn -> do
    result <- runElecCommand conn configDir siteDbDir prod verbose mGetCpPce cmd
    case result of
      ElecInscrit    r -> afficherResultat r
      ElecDesinscrit r -> afficherDesinscription r
      ElecIngere     r -> afficherIngererElec r

runCommand configDir prod verbose siteDbDir (CmdGaz cmd) = do
  session <- initSession prod False False
  let mGetCpPrm = Just (codePostalPrm verbose prod)
  withRegistry configDir $ \conn -> do
    result <- runGazCommand conn siteDbDir prod verbose session mGetCpPrm cmd
    case result of
      GazInscrit    r -> afficherResultat r
      GazDesinscrit r -> afficherDesinscription r
      GazIngere     r -> afficherIngererGaz r

runCommand _ _ _ siteDbDir (CmdAffiche cmd) =
  runAfficheCommand siteDbDir cmd

runCommand configDir _ _ siteDbDir (CmdInfoSite siteId) =
  withRegistry configDir $ \regConn -> do
    mSite <- lookupBySiteId regConn siteId
    site  <- maybe (fail $ "Site non trouvé : " <> show siteId) return mSite

    mElec <- case srPrm site of
      Nothing  -> return Nothing
      Just prm -> Just <$> infoElecPrm siteDbDir prm siteId

    mGaz <- case srPce site of
      Nothing -> return Nothing
      Just _  -> Just <$> bracket (openSiteDbGaz siteDbDir siteId) close (\conn -> do
        today <- utctDay <$> getCurrentTime
        let start3 = T.pack (show (addDays (-1095) today))
            end    = T.pack (show today)
        dC  <- derniereDate conn "gaz_conso" "fin"
        dCI <- derniereDate conn "gaz_conso_informative" "fin"
        dI  <- derniereDate conn "gaz_injection" "fin"
        cont <- derniereInfosContractuelles conn
        tech <- derniereInfosTechniques conn
        tC  <- detectionTrousContinu conn start3 end "gaz_conso"
        tCI <- detectionTrousContinu conn start3 end "gaz_conso_informative"
        return GazInfoBilan
          { gibDerniereConso     = dC
          , gibDerniereConsoInfo = dCI
          , gibDerniereInj       = dI
          , gibContractuelles    = cont
          , gibTechniques        = tech
          , gibTrousConso        = tC
          , gibTrousConsoInfo    = tCI
          , gibAvecInjections    = srGazAvecInjections site
          })

    afficherInfoSite site mElec mGaz

runCommand configDir prod verbose siteDbDir (CmdSupprimerTout siteId) = do
  let callbacks = DesinscriptionCallbacks
        { cbDeleteElec  = deleteElecData
        , cbDeleteGaz   = deleteGazData
        , cbArreterSge  = arreterServicesSge verbose prod
        }
  withRegistry configDir $ \conn -> do
    result <- supprimerSite conn siteDbDir prod verbose callbacks siteId
    afficherDesinscription result


runAfficheCommand :: FilePath -> AfficheCommand -> IO ()
runAfficheCommand siteDbDir (AfficheElec sous siteId mPeriode mDeb mFin) =
  bracket (openSiteDbElec siteDbDir siteId) close $ \conn -> do
    explicites <- datesExplicites mDeb mFin
    fenetre    <- maybe (fenetreElecParDefaut conn sous) (return . Just) explicites
    case fenetre of
      Nothing -> putStrLn "(aucune donnée)"
      Just (deb, fin) -> do
        let periode = fromMaybe (periodeParDefaut (isNothing explicites) sous) mPeriode
            p = toElecPeriode periode
        rows <- case sous of
          ElecEnergie -> ElecAgg.aggregateEnergy     conn "CONS" "EA" p deb fin
          ElecCourbe  -> do
            rowsBest <- ElecAgg.aggregateCurve conn "CONS" "PA" "BEST" p deb fin
            if null rowsBest
              then ElecAgg.aggregateCurve conn "CONS" "PA" "BRUT" p deb fin
              else return rowsBest
          ElecPmax    -> ElecAgg.aggregatePmax       conn "PMA" p deb fin
          ElecIndex   -> ElecAgg.aggregateIndexDelta conn "EA"  p deb fin
        let title = elecTitle sous <> " — " <> deb <> " → " <> fin
        let lbl = shortenLabel periode
        barChart title [(lbl (ElecAgg.agPeriode r), ElecAgg.agSomme r) | r <- rows]

runAfficheCommand siteDbDir (AfficheGaz sous siteId mPeriode mDeb mFin) =
  bracket (openSiteDbGaz siteDbDir siteId) close $ \conn -> do
    explicites <- datesExplicites mDeb mFin
    fenetre    <- maybe (fenetreGazParDefaut conn sous) (return . Just) explicites
    case fenetre of
      Nothing -> putStrLn "(aucune donnée)"
      Just (deb, fin) -> do
        let periode = fromMaybe (maybe ParJour (const ParMois) explicites) mPeriode
            p = toGazPeriode periode
        rows <- case sous of
          GazConso     -> GazAgg.aggregateGazConso     conn p deb fin
          GazConsoInfo -> GazAgg.aggregateGazConsoInfo  conn p deb fin
          GazInjection -> GazAgg.aggregateGazInjection  conn p deb fin
        let title = gazTitle sous <> " — " <> deb <> " → " <> fin
        let lbl = shortenLabel periode
        barChart title [(lbl (GazAgg.gazAgPeriode r), GazAgg.gazAgSomme r) | r <- rows]

-- | Dates données sur la ligne de commande : les deux ou aucune.
datesExplicites :: Maybe Text -> Maybe Text -> IO (Maybe (Text, Text))
datesExplicites (Just d) (Just f) = return (Just (d, f))
datesExplicites Nothing  Nothing  = return Nothing
datesExplicites _        _        =
  fail "Indiquer --debut et --fin ensemble, ou aucun des deux (dernières données par défaut)"

-- | Granularité par défaut : avec dates explicites le mois (comportement historique),
--   sans dates la courbe de charge au pas de 30 min et le reste au jour.
periodeParDefaut :: Bool -> ElecSousType -> Periode
periodeParDefaut False _          = ParMois
periodeParDefaut True  ElecCourbe = Par30Min
periodeParDefaut True  _          = ParJour

-- | Nombre de jours affichés par défaut (dernière date incluse).
joursParDefaut :: Integer
joursParDefaut = 30

-- | Fenêtre par défaut des données électricité, calculée à partir de la dernière donnée en base :
--   30 jours (énergie, Pmax, index) ou 24 h (courbe de charge, 48 points de 30 min).
fenetreElecParDefaut :: Connection -> ElecSousType -> IO (Maybe (Text, Text))
fenetreElecParDefaut conn sous = case sous of
  ElecEnergie -> fenetreJours 0 id               <$> derniereDateEnergie conn
  ElecPmax    -> fenetreJours 0 finDeJour        <$> derniereDatePmax conn
  ElecIndex   -> fenetreJours 1 finDeJour        <$> derniereHorodateIndex conn
  ElecCourbe  -> fenetre24h                      <$> derniereHorodateCourbe conn

-- | Idem pour le gaz : 30 derniers jours.
fenetreGazParDefaut :: Connection -> GazSousType -> IO (Maybe (Text, Text))
fenetreGazParDefaut conn sous =
  fenetreJours 0 finDeJour <$> derniereDate conn table "debut"
  where
    table = case sous of
      GazConso     -> "gaz_conso"
      GazConsoInfo -> "gaz_conso_informative"
      GazInjection -> "gaz_injection"

finDeJour :: Text -> Text
finDeJour d = d <> "T23:59:59"

-- | @fenetreJours extra fin dernier@ : de (dernier jour − 29 − extra) au dernier jour.
--   @extra = 1@ pour les index (un delta nécessite le relevé précédent).
fenetreJours :: Integer -> (Text -> Text) -> Maybe Text -> Maybe (Text, Text)
fenetreJours extra fin mDernier = do
  dernier <- mDernier
  jour    <- parseTimeM True defaultTimeLocale "%Y-%m-%d" (T.unpack (T.take 10 dernier)) :: Maybe Day
  let debut = addDays (negate (joursParDefaut - 1 + extra)) jour
  return (T.pack (showGregorian debut), fin (T.pack (showGregorian jour)))

-- | 24 h se terminant à la dernière horodate : 48 tranches de 30 min, de la tranche
--   contenant la dernière horodate (incluse) en remontant de 47 tranches.
fenetre24h :: Maybe Text -> Maybe (Text, Text)
fenetre24h mDernier = do
  dernier <- mDernier
  t       <- parseTimeM True defaultTimeLocale "%Y-%m-%dT%H:%M:%S" (T.unpack dernier) :: Maybe UTCTime
  let tranche   = 1800 :: Integer
      secondes  = floor (utcTimeToPOSIXSeconds t) :: Integer
      debTranche = (secondes `div` tranche - 47) * tranche
  return (fmtHorodate (posixSecondsToUTCTime (fromInteger debTranche)), fmtHorodate t)
  where fmtHorodate = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S"

toElecPeriode :: Periode -> ElecAgg.AggregationPeriod
toElecPeriode Par5Min    = ElecAgg.Par5Min
toElecPeriode Par10Min   = ElecAgg.Par10Min
toElecPeriode Par15Min   = ElecAgg.Par15Min
toElecPeriode Par30Min   = ElecAgg.Par30Min
toElecPeriode ParHeure   = ElecAgg.ParHeure
toElecPeriode ParJour    = ElecAgg.ParJour
toElecPeriode ParSemaine = ElecAgg.ParSemaine
toElecPeriode ParMois    = ElecAgg.ParMois
toElecPeriode ParAn      = ElecAgg.ParAn

toGazPeriode :: Periode -> GazAgg.AggregationPeriod
toGazPeriode Par5Min    = GazAgg.ParJour
toGazPeriode Par10Min   = GazAgg.ParJour
toGazPeriode Par15Min   = GazAgg.ParJour
toGazPeriode Par30Min   = GazAgg.ParJour
toGazPeriode ParHeure   = GazAgg.ParJour
toGazPeriode ParJour    = GazAgg.ParJour
toGazPeriode ParSemaine = GazAgg.ParMois
toGazPeriode ParMois    = GazAgg.ParMois
toGazPeriode ParAn      = GazAgg.ParAn

shortenLabel :: Periode -> Text -> Text
shortenLabel Par5Min  = T.takeEnd 5
shortenLabel Par10Min = T.takeEnd 5
shortenLabel Par15Min = T.takeEnd 5
shortenLabel Par30Min = T.takeEnd 5
shortenLabel _        = T.takeEnd 2

elecTitle :: ElecSousType -> Text
elecTitle ElecEnergie = "Énergie (Wh)"
elecTitle ElecCourbe  = "Courbe de charge (Wh)"
elecTitle ElecPmax    = "Puissance max (VA)"
elecTitle ElecIndex   = "Index — deltas (Wh)"

gazTitle :: GazSousType -> Text
gazTitle GazConso     = "Consommations gaz (kWh)"
gazTitle GazConsoInfo = "Consommations informatives (kWh)"
gazTitle GazInjection = "Injections gaz (kWh)"


-- ---------------------------------------------------------------------------
-- Parsers optparse-applicative

listerParser :: Parser Command
listerParser = CmdLister <$>
  (ListerOpts
    <$> option (eitherReader parseTri)
          (long "par" <> metavar "CHAMP" <> value TriDate
           <> help "Trier par : uuid, prm, pce, date (défaut : date)")
    <*> optional (strOption
          (long "chercher" <> metavar "TERME"
           <> help "Filtrer les lignes contenant TERME dans UUID, PRM ou PCE")))
  where
    parseTri "uuid"  = Right TriUuid
    parseTri "prm"   = Right TriPrm
    parseTri "pce"   = Right TriPce
    parseTri "date"  = Right TriDate
    parseTri s       = Left $ "Champ inconnu : " <> s <> " (uuid|prm|pce|date)"

globalParser :: Parser GlobalOpts
globalParser = GlobalOpts
  <$> optional (strOption (long "config-dir" <> metavar "DIR" <> help "Répertoire de config (défaut : ~/.conso)"))
  <*> switch (long "sandbox" <> help "Utiliser les serveurs sandbox/homologation (défaut : production)")
  <*> switch (long "verbose" <> short 'v' <> help "Afficher les détails des appels API")
  <*> subparser
    (  command "lister"    (info (listerParser <**> helper)      (progDesc "Lister les sites inscrits"))
    <> command "inscrire"  (info (inscrireParser  <**> helper)   (progDesc "Inscrire un PRM ou PCE"))
    <> command "supprimer" (info (supprimerParser <**> helper)   (progDesc "Supprimer un PRM, PCE ou site"))
    <> command "ingerer"   (info (ingererParser   <**> helper)   (progDesc "Ingérer les données depuis les APIs"))
    <> command "afficher"  (info (afficheParser   <**> helper)   (progDesc "Afficher des données sous forme de graphique"))
    <> command "info"      (info (infoSiteParser   <**> helper)   (progDesc "Afficher le bilan d'un site (lecture seule)"))
    )

inscrireParser :: Parser Command
inscrireParser = subparser
  (  command "prm" (info (CmdElec <$> elecInscrirePrmParser <**> helper) (progDesc "Inscrire un PRM (Enedis SGE)"))
  <> command "pce" (info (CmdGaz  <$> gazInscrirePceParser  <**> helper) (progDesc "Inscrire un PCE (GRDF ADICT)"))
  )

ingererParser :: Parser Command
ingererParser = subparser
  (  command "gaz"  (info (CmdGaz  <$> gazIngererParser  <**> helper)
       (progDesc "Ingérer les données GRDF ADICT pour tous les PCEs inscrits"))
  <> command "elec" (info (CmdElec <$> elecIngererParser <**> helper)
       (progDesc "Ingérer les données Enedis via SFTP (R6x/C68)"))
  )

supprimerParser :: Parser Command
supprimerParser = subparser
  (  command "prm"  (info (CmdElec <$> elecSupprimerPrmParser <**> helper) (progDesc "Arrêt SGE + suppression données élec"))
  <> command "pce"  (info (CmdGaz  <$> gazSupprimerPceParser  <**> helper) (progDesc "Suppression données gaz"))
  <> command "tout" (info (CmdSupprimerTout <$> uuidArg "UUID du site à supprimer entièrement" <**> helper) (progDesc "Suppression complète du site (arrêt SGE si PRM + suppression fichier .db)"))
  )

infoSiteParser :: Parser Command
infoSiteParser = CmdInfoSite <$> uuidArg "UUID du site"

uuidArg :: String -> Parser SiteId
uuidArg h = argument (eitherReader parseUUID) (metavar "UUID" <> help h)
  where
    parseUUID s = case UUID.fromString s of
      Just u  -> Right (SiteId u)
      Nothing -> Left $ "UUID invalide : " <> s

afficheParser :: Parser Command
afficheParser = CmdAffiche <$> subparser
  (  command "elec" (info (elecAfficheParser <**> helper) (progDesc "Données électricité"))
  <> command "gaz"  (info (gazAfficheParser  <**> helper) (progDesc "Données gaz"))
  )

elecAfficheParser :: Parser AfficheCommand
elecAfficheParser = subparser
  (  command "energie" (info (elecSousParser ElecEnergie <**> helper) (progDesc "Énergies quotidiennes (Wh)"))
  <> command "courbe"  (info (elecSousParser ElecCourbe  <**> helper) (progDesc "Courbe de charge agrégée (Wh)"))
  <> command "pmax"    (info (elecSousParser ElecPmax    <**> helper) (progDesc "Puissance maximale (VA)"))
  <> command "index"   (info (elecSousParser ElecIndex   <**> helper) (progDesc "Index — delta entre relevés (Wh)"))
  )

elecSousParser :: ElecSousType -> Parser AfficheCommand
elecSousParser sous = AfficheElec sous
  <$> uuidArg "UUID du site"
  <*> periodeOption
  <*> dateOption "debut" "Date de début (YYYY-MM-DD)"
  <*> dateOption "fin"   "Date de fin (YYYY-MM-DD)"

gazAfficheParser :: Parser AfficheCommand
gazAfficheParser = subparser
  (  command "conso"      (info (gazSousParser GazConso     <**> helper) (progDesc "Consommations publiées (kWh)"))
  <> command "conso-info" (info (gazSousParser GazConsoInfo <**> helper) (progDesc "Consommations informatives (kWh)"))
  <> command "injection"  (info (gazSousParser GazInjection <**> helper) (progDesc "Injections (kWh)"))
  )

gazSousParser :: GazSousType -> Parser AfficheCommand
gazSousParser sous = AfficheGaz sous
  <$> uuidArg "UUID du site"
  <*> periodeOption
  <*> dateOption "debut" "Date de début (YYYY-MM-DD)"
  <*> dateOption "fin"   "Date de fin (YYYY-MM-DD)"

periodeOption :: Parser (Maybe Periode)
periodeOption = optional $ option (eitherReader parsePeriode)
  (  long "par"
  <> metavar "GRANULARITE"
  <> help "Granularité : 5min, 10min, 15min, 30min, heure, jour, semaine, mois, an (défaut : mois avec dates, sinon jour ; 30min pour la courbe)"
  )
  where
    parsePeriode "5min"    = Right Par5Min
    parsePeriode "10min"   = Right Par10Min
    parsePeriode "15min"   = Right Par15Min
    parsePeriode "30min"   = Right Par30Min
    parsePeriode "heure"   = Right ParHeure
    parsePeriode "jour"    = Right ParJour
    parsePeriode "semaine" = Right ParSemaine
    parsePeriode "mois"    = Right ParMois
    parsePeriode "an"      = Right ParAn
    parsePeriode s         = Left $ "Granularité invalide : " <> s <> " (5min|10min|15min|30min|heure|jour|semaine|mois|an)"

dateOption :: String -> String -> Parser (Maybe Text)
dateOption l h = optional (strOption (long l <> metavar "DATE" <> help (h <> " — à indiquer avec l'autre date ; sans dates : 30 derniers jours (courbe : 24 h)")))
