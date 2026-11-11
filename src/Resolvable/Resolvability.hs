{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TupleSections #-}
module Resolvable.Resolvability
  ( RComp(..)
  , nsesTerm
  , fromZone
  , compileRRSet
  , compileConfig ) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, throwE)
import Data.List (find)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe)
import qualified Data.Set as S

import NameConstraint
import Resolvable.Prolog.Core
import Resolvable.Prolog.TermView
import Resolvable.Prolog.Reverse (asRRSigData)
import DNS.Name
import DNS.Record
import qualified DNS.RecordType as T
import DNS.RRSet (RRSet, nsNames, rrsetType, getAliased)
import DNS.Zone (collectReferrals, apexNameServers)
import DNS.ZoneFile as Z
import Util.Fresh (Fresh, freshId)
import Util.Monad

type RootZoneT = Term
type ZoneNSesT = Term

nsesTerm :: Foldable f => f (Name String) -> ZoneNSesT
nsesTerm = list . foldr ((:) . nameTerm) []

injectLast :: Term -> Term -> Term
injectLast newLast t = case toView t of
  v@(TVList _ _ ) -> rec v
  _ -> t
  where
    rec :: TermView -> Term
    rec TVEmptyList = tList newLast emptyList
    rec (TVList a b) = tList a (rec (toView b))
    -- x cannot be a list
    rec x = tList newLast (fromView x)

captureListTail :: Term -> Term -> Term
captureListTail captureWith t = case toView t of
  v@(TVList _ _) -> rec v
  _ -> t
  where
    rec :: TermView -> Term
    rec (TVList a b) = tList a (rec (toView b))
    rec _ = captureWith

data RComp = RComp
  { rid :: Int
  , fromType :: T.Type }
  deriving (Eq, Ord)

synthesisCases :: [ConstrainedName -> Fresh (Term, [Term])]
synthesisCases = [nameWithoutSynthesis', nameWithSynthesis]
  where
    nameWithoutSynthesis' :: ConstrainedName -> Fresh (Term, [Term])
    nameWithoutSynthesis' n = return (nameWithoutSynthesis n, [])

resolvableBase :: ZoneNSesT -> ConstrainedName -> Bool -> ConstrainedRRSet -> Fresh (S.Set (Rule RComp))
resolvableBase nses zone isReferral (Named n rds@((RData _ _ ty) NE.:| _)) =
  foreachM synthesisCases $ \synth -> do
    (n', cs) <- synth n
    ra <- rann
    return $ S.singleton $ Rule ra (resolves nses (typeTerm ty) zoneTerm zoneTerm n' (rrsetTerm rds) bot noVal (ad 0)) cs
    where
      zoneTerm :: Term
      zoneTerm = if isReferral then referralZone else nameWithoutSynthesis zone

      rann :: Fresh RComp
      rann = do
        ruleId <- freshId
        return $ RComp ruleId (toType ty)

dnssecTypeNeqs :: Term -> [Term]
dnssecTypeNeqs t = map ($ t) [(\= dsType), (\= dnskeyType), (\= rrsigType), (\= nsecType), (\= nsec3Type)]

resolvableStep :: RootZoneT -> ZoneNSesT -> ZoneNSesT -> ConstrainedName -> ConstrainedRRSet -> Fresh (S.Set (Rule RComp))
resolvableStep rootZ roots nses (nameWithoutSynthesis -> zone) rrset@(Named n rs) = go (rrsetType rrset)
  where
    rannot :: T.Type -> Fresh RComp
    rannot ty = do
      ruleId <- freshId
      return $ RComp ruleId ty

    ownerNoSynth :: Term
    ownerNoSynth = nameWithoutSynthesis n

    glueCases :: Name String -> [Fresh (Term, Term)]
    glueCases delegated =
      return (nses, referralZone) : [ (roots,) <$> wildcard | not (isSubDomain delegated (toStringName n)) ]

    go :: T.Type -> Fresh (S.Set (Rule RComp))
    go r = case r of
      T.NS  | ownerNoSynth == zone -> return S.empty
            | otherwise ->
        let delegated = nsNames rs
            delegatedT = nsesTerm delegated
        in mconcat <$> sequence
          [ foreachM [aType, aaaaType] $ \glueType -> foreachM delegated $ \s -> foreachM (glueCases s) $ \glueCase ->
              do
                (nTail, t, zOrg, d, v, a, alias) <- freshVars7 ("N", "T", "Z_Org", "D", "V", "A", "Alias")
                let n' = captureListTail nTail ownerNoSynth
                rann <- rannot r
                (glueServers, glueZone) <- glueCase
                (glueZOrg, glueData) <- (,) <$> wildcard <*> wildcard
                return (S.singleton $ Rule rann (resolves nses t zone zOrg n' d alias v a)
                  [ isName n'
                  , resolves glueServers glueType glueZone glueZOrg (nameTerm s) glueData bot noVal (ad 0)
                  , zone \= zOrg
                  , resolves delegatedT t ownerNoSynth zOrg n' d alias v a ])
            , do  -- Validated via DS
                (nTail, t, zOrg, d, dDS, kValDS, kValChildRef, kValChild) <- freshVars8 ("N", "T", "Z_Org", "D", "D_DS", "K_DS", "K_ChildRef", "K_Child")
                let n' = captureListTail nTail ownerNoSynth
                rann <- rannot r
                return $ S.singleton $ Rule rann (resolves nses t zone zOrg n' d bot (val kValDS) (ad 1))
                  (dnssecTypeNeqs t ++
                  [ isName n'
                  , resolves nses dsType zone zone ownerNoSynth dDS bot (val kValDS) (ad 1)
                  , zone \= zOrg
                  , resolves nses t zone zOrg n' d bot (val kValChild) (ad 1)
                  , member kValChildRef dDS
                  , digestValid ownerNoSynth kValChild kValChildRef
                  ])
            , do  -- NSEC for unsigned subzone
                (nTail, t, zOrg, d, dNSEC, kValNSEC) <- freshVars6 ("N", "T", "Z", "D", "D_NSEC", "K_NSEC")
                childKey <- wildcard
                let n' = captureListTail nTail ownerNoSynth
                rann <- rannot r
                return $ S.singleton $ Rule rann (resolves nses t zone zOrg n' d bot (val kValNSEC) (ad 0))
                  (dnssecTypeNeqs t ++
                  [ isName n'
                  , resolves nses nsecType zone zone ownerNoSynth (list [dNSEC]) bot (val kValNSEC) (ad 1)
                  , nsecUnsigned ownerNoSynth dNSEC
                  , zone \= zOrg
                  , resolves nses t zone zOrg n' d bot childKey (ad 1) ])
            , do  -- NSEC3 for owner for unsigned subzone
                (nTail, t, zOrg, d, nsecV, dNSEC, kValNSEC) <- freshVars7 ("N", "T", "Z_Org", "D", "N_NSEC", "D_NSEC", "K_NSEC")
                childVal <- wildcard
                let nNSEC = injectLast nsecV zone
                let n'' = captureListTail nTail ownerNoSynth
                rann <- rannot r
                return $ S.singleton $ Rule rann (resolves nses t zone zOrg n'' d bot (val kValNSEC) (ad 0))
                  (dnssecTypeNeqs t ++
                  [ isName n''
                  , resolves nses nsec3Type zone zone nNSEC (list [dNSEC]) bot (val kValNSEC) (ad 1)
                  , nsec3Unsigned ownerNoSynth nNSEC dNSEC
                  , zone \= zOrg
                  , resolves nses t zone zOrg n'' d bot childVal (ad 1) ])
            , do  -- NSEC3 closest encloser proof for unsigned subzone
              (nTail, t,  zOrg, d, nsecV, nsecV', dNSEC, dNSEC', kValNSEC) <- freshVars9 ("N", "T", "Z_Org", "D", "N_NSEC", "N_NSEC", "D_NSEC", "D_NSEC", "K_NSEC")
              childVal <- wildcard
              let n'' = captureListTail nTail ownerNoSynth
              let nNSEC = injectLast nsecV zone
              let nNSEC' = injectLast nsecV' zone
              rann <- rannot r
              return $ S.singleton $ Rule rann (resolves nses t zone zOrg n'' d bot (val kValNSEC) (ad 0))
                (dnssecTypeNeqs t ++
                [ isName n''
                , resolves nses nsec3Type zone zone nNSEC (list [dNSEC]) bot (val kValNSEC) (ad 1)
                , resolves nses nsec3Type zone zone nNSEC' (list [dNSEC']) bot (val kValNSEC) (ad 1)
                , closestEncloser ownerNoSynth nNSEC dNSEC nNSEC' dNSEC'
                , zone \= zOrg
                , resolves nses t zone zOrg n'' d bot childVal (ad 1) ])
            ]
      T.CNAME ->
        let cname = maybe (error "invariant error") nameTerm (getAliased rrset)
        in foreachM synthesisCases $ \synth -> S.fromList <$> sequence
        [ do  -- Authenticated
          (n', cs) <- synth n
          (t, zOrg, d, kVal, adFinal, adCNAME, adAlias) <- freshVars7 ("T", "Z_Org", "D", "K_Val", "K_Sig", "K_CNAME", "K_Alias")
          targetAlias <- wildcard
          rann <- rannot r
          return $ Rule rann (resolves roots t rootZ zOrg n' d top kVal adFinal)
            (cs ++ dnssecTypeNeqs t ++
              [ t \= cnameType
              , resolves roots cnameType rootZ zone ownerNoSynth (rrsetTerm rs) bot kVal adCNAME
              , resolves roots t rootZ zOrg cname d targetAlias kVal adAlias
              , minTerm adCNAME adAlias adFinal ]) ]
      T.DNAME -> return S.empty
      --   let dname = maybe (error "invariant error") nameTerm (getAliased rrset)
      --   in S.fromList <$> sequence
      --   [ do  -- Unauthenticated
      --     (l, nTail, t, d, targetZone) <- freshVars5 ("L", "N", "T", "D", "Z")
      --     let rewrite = injectLast l . captureListTail nTail
      --     let n' = rewrite ownerNoSynth
      --     -- Do not expect wildcard neq constraints on DNAME records
      --     targetAlias <- wildcard
      --     rann <- rannot r
      --     return $ Rule rann (resolves nses t zone n' d top bot (ad 0))
      --       (dnssecTypeNeqs t ++
      --         [ targetZone \= referralZone
      --         , isName n'
      --         , resolves roots t targetZone (rewrite dname) d targetAlias bot (ad 0) ])
      --   , do  -- Authenticated
      --     (l, nTail, t, d, a, aDNAME, aAlias, targetZone) <- freshVars8 ("L", "N", "T", "D", "A_Answer", "A_DNAME", "A_Alias", "Z")
      --     dnameZone <- wildcard
      --     let rewrite = injectLast l . captureListTail nTail
      --     let n' = rewrite ownerNoSynth
      --     -- Do not expect wildcard neq constraints on DNAME records
      --     targetAlias <- wildcard
      --     rann <- rannot r
      --     return $ Rule rann (resolves nses t zone n' d top top a)
      --       (dnssecTypeNeqs t ++
      --         [ targetZone \= referralZone
      --         , isName n'
      --         , resolves roots dnameType dnameZone ownerNoSynth (rrsetTerm rs) bot top aDNAME
      --         , resolves roots t targetZone (rewrite dname) d targetAlias top aAlias
      --         , minTerm aDNAME aAlias a ]) ]
      -- TODO: Check that sigName is the name of the zone containing the record;
      -- does that mean there ex. a corresponding SOA record? Could be, but seems
      -- technically wrong as there could be intermediate SOA records. It could be
      -- that this will be implicitly addressed by the ad(1) resolution of the
      -- DNSKEY record.
      T.RRSIG -> foreachM (map (exceptUnsafe asRRSigData . rtype) $ NE.toList rs) $
        \sig@(RRSIGData cov _ _ _ _ _ _ _ _) ->
        foreachM synthesisCases $ \synth -> do
          dnskeyRule <- do
            (t, nSigned, d, kAuth, dKey) <- freshVars5 ("T", "N", "D", "K", "D_Key")
            kSig <- wildcard
            rann <- rannot r
            return $ Rule rann
              (resolves nses t zone zone nSigned d bot (val kAuth) (ad 1))
              [ resolves nses t zone zone nSigned d bot (val kSig) (ad 1)
              , resolves nses dnskeyType zone zone zone dKey bot (val kAuth) (ad 1)
              , member kSig dKey ]
          rrsigRule <- do
            (n', cs) <- synth n
            (d, d_KEY, kSig) <- freshVars3 ("D", "D_KEY", "K_Sig")
            rann <- rannot r
            return $ S.singleton $ Rule rann
              (resolves nses (ttypeTerm cov) zone zone n' d bot (val kSig) (ad 1))
              (cs ++  [ isName n'
                      , resolves nses (ttypeTerm cov) zone zone n' d bot noVal (ad 0)
                      , resolves nses dnskeyType zone zone zone d_KEY bot noVal (ad 0)
                      , member kSig d_KEY
                      , rrsigValid ownerNoSynth d (TComplex (RRSIG sig)) kSig ])
          return $ if cov == T.DNSKEY then S.insert dnskeyRule rrsigRule else rrsigRule
      T.A -> return S.empty
      T.AAAA -> return S.empty
      T.TXT -> return S.empty
      T.ZONEMD -> return S.empty
      T.MX -> return S.empty
      T.SOA -> return S.empty
      T.NSEC -> return S.empty
      T.NSEC3 -> return S.empty
      T.NSEC3PARAM -> return S.empty
      T.DS -> return S.empty
      T.DNSKEY -> return S.empty

compileRRSet :: RootZoneT -> ZoneNSesT -> ZoneNSesT -> ConstrainedName -> Bool -> ConstrainedRRSet -> Fresh (S.Set (Rule RComp))
compileRRSet rootZ roots nses zone isReferral rs =
  (<>) <$> resolvableBase nses zone isReferral rs <*> resolvableStep rootZ roots nses zone rs

trustedKey :: RRSet String -> Fresh (Rule RComp)
trustedKey (Named n dsData) = undefined
  -- do
  -- i <- freshId
  -- nses <- wildcard
  -- return $ Rule (RComp i T.DS) (resolves nses dsType (nameTerm n) (nameTerm n) (rrsetTerm dsData) bot top (ad 1)) []

fromZone :: RootZoneT -> ZoneNSesT -> Zone ConstrainedLabel -> Fresh (S.Set (Rule RComp))
fromZone rootZ roots z = do
    let (z', referrals) = collectReferrals z
    authoritative <- mapM (comp False) (allRRSets z')
    nonAuthoritative <-  mapM (comp True) referrals
    return $ mconcat (authoritative ++ nonAuthoritative)
  where
    zoneNSesT :: ZoneNSesT
    zoneNSesT = nsesTerm $ fromMaybe (error "invariant error") (apexNameServers z)

    comp :: Bool -> ConstrainedRRSet -> Fresh (S.Set (Rule RComp))
    comp = compileRRSet rootZ roots zoneNSesT (zoneName z)

compileConfig :: Name String -> [RRSet String] -> [Zone ConstrainedLabel] -> ExceptT String Fresh (S.Set (Rule RComp))
compileConfig rootZoneName dsData zones = do
  (zoneNameT, roots) <- maybe (throwE "no root zone data") return $ do
    z <- find isRootZone zones
    rootsT <- nsesTerm <$> apexNameServers z
    return (nameTerm (toStringName $ zoneName z), rootsT)
  -- trustedKeys <- mapM (lift . trustedKey) dsData
  -- return $ foldr S.insert rs trustedKeys
  mconcat <$> mapM (lift . fromZone zoneNameT roots) zones
  where
    isRootZone :: Label a => Zone a -> Bool
    isRootZone = (== rootZoneName) . canonicalName . toStringName . zoneName
