{-# LANGUAGE OverloadedStrings #-}
module Conso.Fr.Gaz.SiteDB.Orchestration.Inscription
  ( inscrirePce
  ) where

import Control.Monad (when)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time
  ( getZonedTime, zonedTimeToLocalTime, localDay
  , addGregorianYearsRollOver, formatTime, defaultTimeLocale )

import Database.SQLite.Simple (Connection)

import Conso.Fr.Gaz.Adict.Adict (AdictSession)
import Conso.Fr.Gaz.Adict.DroitAcces (declarerDroitAcces)
import Conso.Fr.Gaz.Adict.DroitsAcces (rechercherDroitsAcces)
import Conso.Fr.Gaz.Adict.Types
  ( DemandeAccesIn(..), RetourDemandeAcces(..)
  , FiltreAcces(..), DroitAcces(..), EtatDroitAcces(..) )

import Conso.Fr.SiteDB.Types (SiteId(..), Prm(..), Pce(..), SiteRef(..))
import Conso.Fr.SiteDB.Registry.Operations
  ( lookupByPce, lookupByPrm, lookupBySiteId, createSite, linkPce
  , setGazAvecInjections )
import Conso.Fr.SiteDB.Orchestration.Types
import Conso.Fr.SiteDB.Orchestration.Adresses (verifierCoherence)

import Conso.Fr.Gaz.SiteDB.Orchestration.Adresse (codePostalPce)


inscrirePce :: Connection -> Bool -> Bool
            -> AdictSession
            -> Maybe GetCodePostal  -- ^ code postal PRM, fourni par conso-site-db-elec si disponible
            -> InscriptionPceParams
            -> IO InscriptionResult
inscrirePce conn prod verbose session mGetCpPrm params = do
  (siteId, created) <- resoudreSite
  setGazAvecInjections conn siteId (ipeAvecInjections params)
  adictResult <- gererDroitAcces session (ipePce params) (ipeCodePostal params) (ipeEmail params) (ipeAccord params) (ipeAvecInjections params)
  return $ InscriptionResult siteId created [] (Just adictResult)
  where
    pce = Pce (ipePce params)

    resoudreSite = case ipeRattachement params of
      Standalone         -> creerOuTrouver conn pce
      ParPrm prmT force  -> rattacherAuPrm conn prod verbose session mGetCpPrm pce (Prm prmT) force
      ParSite uuid force -> rattacherAuSite conn prod verbose session mGetCpPrm pce (SiteId uuid) force
      ParPce _ _         -> fail "ParPce invalide dans inscrirePce"


creerOuTrouver :: Connection -> Pce -> IO (SiteId, Bool)
creerOuTrouver conn pce = do
  mExisting <- lookupByPce conn pce
  case mExisting of
    Just sid -> return (sid, False)
    Nothing  -> do
      sid <- createSite conn Nothing (Just pce) Nothing
      return (sid, True)


rattacherAuPrm :: Connection -> Bool -> Bool -> AdictSession -> Maybe GetCodePostal -> Pce -> Prm -> Bool -> IO (SiteId, Bool)
rattacherAuPrm conn prod verbose session mGetCpPrm pce@(Pce pceT) prm@(Prm prmT) force = do
  mPrmSite <- lookupByPrm conn prm
  targetSiteId <- maybe (fail $ "PRM " <> T.unpack prmT <> " non inscrit dans le registre") return mPrmSite
  verifierConflitPce conn pce targetSiteId
  checkAdresses verbose prod session mGetCpPrm prmT pceT force
  mPceSite <- lookupByPce conn pce
  when (isNothing mPceSite) $ linkPce conn targetSiteId pce
  return (targetSiteId, isNothing mPceSite)


rattacherAuSite :: Connection -> Bool -> Bool -> AdictSession -> Maybe GetCodePostal -> Pce -> SiteId -> Bool -> IO (SiteId, Bool)
rattacherAuSite conn prod verbose session mGetCpPrm pce@(Pce pceT) siteId force = do
  mSite <- lookupBySiteId conn siteId
  site  <- maybe (fail $ "Site non trouvé dans le registre : " <> show siteId) return mSite
  verifierConflitPce conn pce siteId
  case (srPrm site, mGetCpPrm) of
    (Just (Prm prmT), Just getCpPrm) -> checkAdresses verbose prod session (Just getCpPrm) prmT pceT force
    _                                -> return ()
  mPceSite <- lookupByPce conn pce
  when (isNothing mPceSite) $ linkPce conn siteId pce
  return (siteId, isNothing mPceSite)


verifierConflitPce :: Connection -> Pce -> SiteId -> IO ()
verifierConflitPce conn pce targetSiteId = do
  mPceSite <- lookupByPce conn pce
  case mPceSite of
    Just sid | sid /= targetSiteId ->
      fail $ "PCE déjà inscrit sous un site différent : " <> show sid
    _ -> return ()


checkAdresses :: Bool -> Bool -> AdictSession -> Maybe GetCodePostal -> Text -> Text -> Bool -> IO ()
checkAdresses _ _ _ _ _ _ True = return ()
checkAdresses verbose _prod session (Just getCpPrm) prmT pceT False = do
  verif <- verifierCoherence verbose getCpPrm (codePostalPce session) prmT pceT
  case verif of
    CodePostauxIdentiques -> return ()
    Mismatch cpP cpC ->
      fail $ "Codes postaux différents — PRM: " <> T.unpack cpP
          <> ", PCE: " <> T.unpack cpC
          <> "\nUtilisez --force pour ignorer."
    VerifImpossible e ->
      fail $ "Vérification d'adresse impossible : " <> e
checkAdresses _ _ _ Nothing _ _ False = return ()


gererDroitAcces :: AdictSession -> Text -> Text -> Maybe Text -> Accord -> Bool -> IO (Either String Text)
gererDroitAcces session pceT cp mEmail accord avecInj = do
  mActif <- droitActif session pceT
  case mActif of
    Just idActif -> return $ Right idActif
    Nothing      -> declarerAcces session pceT cp mEmail accord avecInj


droitActif :: AdictSession -> Text -> IO (Maybe Text)
droitActif session pceT = do
  let filtre = FiltreAcces
        { fa_role_tiers             = []
        , fa_id_pce                 = [pceT]
        , fa_statut_controle_preuve = []
        , fa_etat_droit_acces       = [EtatActive]
        }
  result <- rechercherDroitsAcces session filtre
  return $ case result of
    Left _      -> Nothing
    Right []    -> Nothing
    Right (d:_) -> da_id_droit_acces d


declarerAcces :: AdictSession -> Text -> Text -> Maybe Text -> Accord -> Bool -> IO (Either String Text)
declarerAcces session pceT cp mEmail accord avecInj = do
  today <- localDay . zonedTimeToLocalTime <$> getZonedTime
  let debut = formatTime defaultTimeLocale "%Y-%m-%d" today
      fin   = formatTime defaultTimeLocale "%Y-%m-%d" (addGregorianYearsRollOver 3 today)
      injDebut = if avecInj then Just (T.pack debut) else Nothing
      injFin   = if avecInj then Just (T.pack fin)   else Nothing
      demande = DemandeAccesIn
        { din_role_tiers                        = "AUTORISE_CONTRAT_FOURNITURE"
        , din_raison_sociale                    = raisonSociale
        , din_nom_titulaire                     = nomTitulaire
        , din_code_postal                       = cp
        , din_courriel_titulaire                = mEmail
        , din_numero_telephone_mobile_titulaire = Nothing
        , din_date_debut_droit_acces            = Just (T.pack debut)
        , din_date_fin_droit_acces              = Just (T.pack fin)
        , din_perim_donnees_conso_debut         = Just (T.pack debut)
        , din_perim_donnees_conso_fin           = Just (T.pack fin)
        , din_perim_donnees_inj_debut           = injDebut
        , din_perim_donnees_inj_fin             = injFin
        , din_perim_donnees_contractuelles      = Just "true"
        , din_perim_donnees_techniques          = Just "true"
        , din_perim_donnees_informatives        = Just "true"
        , din_perim_donnees_publiees            = Just "true"
        }
  result <- declarerDroitAcces session pceT demande
  return $ case result of
    Left err -> Left (show err)
    Right da -> Right (fromMaybe "(aucun id)" (rda_id_droit_acces da))
  where
    (nomTitulaire, raisonSociale) = case accord of
      AccordNom nom        -> (Just nom, Nothing)
      AccordDenomination d -> (Nothing, Just d)
