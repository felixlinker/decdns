{-# LANGUAGE ScopedTypeVariables #-}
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
import DNS.SEC.Verification (isDNSSECKey)
import DNS.RRSet (nsNames, rrsetType, getAliased)
import DNS.Zone (collectReferrals, apexNameServers)
import DNS.ZoneFile as Z
import Util.Fresh (Fresh, freshId)
import Util.Monad

type RootZoneT = STerm
type ZoneNSesT = STerm

nsesTerm :: Foldable f => f (Name String) -> Term a
nsesTerm = list . foldr ((:) . nameTerm) []

injectLast :: forall a. Term a -> Term a -> Term a
injectLast newLast t = case toView t of
  v@(TVList _ _ ) -> rec v
  TVEmptyList -> rec TVEmptyList
  _ -> t
  where
    rec :: TermView a -> Term a
    rec TVEmptyList = tList newLast emptyList
    rec (TVList a b) = tList a (rec (toView b))
    -- x cannot be a list
    rec x = tList newLast (fromView x)

captureListTail :: forall a. Term a -> Term a -> Term a
captureListTail captureWith t = case toView t of
  v@(TVList _ _) -> rec v
  _ -> t
  where
    rec :: TermView a -> Term a
    rec (TVList a b) = tList a (rec (toView b))
    rec _ = captureWith

data RComp = RComp
  { rid :: Int
  , fromType :: Maybe T.Type }
  deriving (Eq, Ord)

instance Show RComp where
  show r = show (rid r)

synthesisCases :: [ConstrainedName -> Fresh (STerm, [STerm])]
synthesisCases = [nameWithoutSynthesis', nameWithSynthesis]
  where
    nameWithoutSynthesis' :: ConstrainedName -> Fresh (STerm, [STerm])
    nameWithoutSynthesis' n = return (nameWithoutSynthesis n, [])

resolvableBase :: ZoneNSesT -> STerm -> Bool -> ConstrainedRRSet -> Fresh (S.Set (Rule RComp))
resolvableBase nses zoneT isReferral (Named n rds@((RData _ _ ty) NE.:| _)) =
  foreachM synthesisCases $ \synth -> do
    (n', cs) <- synth n
    ra <- rann
    return $ S.singleton $ Rule ra (resolves nses (typeTerm ty) zoneTerm zoneTerm n' (rrsetTerm rds) bot noVal (ad 0)) cs
    where
      zoneTerm :: STerm
      zoneTerm = if isReferral then referralZone else zoneT

      rann :: Fresh RComp
      rann = do
        ruleId <- freshId
        return $ RComp ruleId (Just $ toType ty)

dnssecTypeNeqsDNSKEY :: Term a -> [Term a]
dnssecTypeNeqsDNSKEY t = map ($ t) [(\= dsType), (\= rrsigType), (\= nsecType), (\= nsec3Type)]

dnssecTypeNeqs :: Term a -> [Term a]
dnssecTypeNeqs t = t \= dnskeyType : dnssecTypeNeqsDNSKEY t

resolvableStep :: RootZoneT -> ZoneNSesT -> ZoneNSesT -> STerm -> ConstrainedRRSet -> Fresh (S.Set (Rule RComp))
resolvableStep rootZ roots nses zone rrset@(Named n rs) = go (rrsetType rrset)
  where
    rannot :: T.Type -> Fresh RComp
    rannot ty = do
      ruleId <- freshId
      return $ RComp ruleId (Just ty)

    ownerNoSynth :: STerm
    ownerNoSynth = nameWithoutSynthesis n

    glueCases :: Name String -> [Fresh (STerm, STerm)]
    glueCases delegated =
      return (nses, referralZone) : [ (roots,) <$> wildcard | not (isSubDomain delegated (toStringName n)) ]

    dnssecKeys :: [DNSKEYData]
    dnssecKeys = filter isDNSSECKey $ dnskeys rs

    go :: T.Type -> Fresh (S.Set (Rule RComp))
    go r = case r of
      T.NS  | ownerNoSynth == zone -> return S.empty
            | otherwise ->
        let delegated = nsNames rs
            delegatedT = nsesTerm delegated
        in foreachM [aType, aaaaType] $ \glueType -> foreachM delegated $ \s -> foreachM (glueCases s) $ \glueCase -> do
          (glueServers, glueZone) <- glueCase
          (glueZOrg, glueData) <- (,) <$> wildcard <*> wildcard
          let glue = resolves glueServers glueType glueZone glueZOrg (nameTerm s) glueData bot noVal (ad 0)
          mconcat <$> sequence
            [ do
                (nTail, t, zOrg, d, alias) <- freshVars5 ("N", "T", "Z_Org", "D", "Alias")
                let n' = captureListTail nTail ownerNoSynth
                rann <- rannot r
                return (S.singleton $ Rule rann (resolves nses t zone zOrg n' d alias noVal (ad 0))
                  [ isName n'
                  , glue
                  , zone \= zOrg
                  , resolves delegatedT t ownerNoSynth zOrg n' d alias noVal (ad 0) ])
            , do  -- Validated via DS
                (nTail, t, zOrg, d, dDS, kValDS, kValChildRef, kValChild) <- freshVars8 ("N", "T", "Z_Org", "D", "D_DS", "K_DS", "K_ChildRef", "K_Child")
                adChild <- freshVar "AD"
                let n' = captureListTail nTail ownerNoSynth
                rann <- rannot r
                return $ S.singleton $ Rule rann (resolves nses t zone zOrg n' d bot (val kValDS) adChild)
                  (dnssecTypeNeqsDNSKEY t ++
                  [ isName n'
                  , resolves nses dsType zone zone ownerNoSynth dDS bot (val kValDS) (ad 1)
                  , glue
                  , zone \= zOrg
                  , resolves delegatedT t ownerNoSynth zOrg n' d bot (val kValChild) adChild
                  , member kValChildRef dDS
                  , digestValid ownerNoSynth kValChild kValChildRef
                  ])
            , do  -- NSEC3 for owner for unsigned subzone
                (nTail, t, zOrg, d, nsecV, dNSEC, kValNSEC) <- freshVars7 ("N", "T", "Z_Org", "D", "N_NSEC", "D_NSEC", "K_NSEC")
                let nNSEC = injectLast nsecV zone
                let n'' = captureListTail nTail ownerNoSynth
                rann <- rannot r
                return $ S.singleton $ Rule rann (resolves nses t zone zOrg n'' d bot (val kValNSEC) (ad 0))
                  (dnssecTypeNeqs t ++
                  [ isName n''
                  , resolves nses nsec3Type zone zone nNSEC (list [dNSEC]) bot (val kValNSEC) (ad 1)
                  , nsec3Unsigned ownerNoSynth nNSEC dNSEC
                  , glue
                  , zone \= zOrg
                  , resolves delegatedT t ownerNoSynth zOrg n'' d bot noVal (ad 0) ])
            , do  -- NSEC3 closest encloser proof for unsigned subzone
              (nTail, t,  zOrg, d, nsecV, nsecV', dNSEC, dNSEC', kValNSEC) <- freshVars9 ("N", "T", "Z_Org", "D", "N_NSEC", "N_NSEC", "D_NSEC", "D_NSEC", "K_NSEC")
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
                , glue
                , zone \= zOrg
                , resolves delegatedT t ownerNoSynth zOrg n'' d bot noVal (ad 0) ])
            , do  -- NSEC for unsigned subzone
                (nTail, t, zOrg, d, dNSEC, kValNSEC) <- freshVars6 ("N", "T", "Z", "D", "D_NSEC", "K_NSEC")
                let n' = captureListTail nTail ownerNoSynth
                rann <- rannot r
                return $ S.singleton $ Rule rann (resolves nses t zone zOrg n' d bot (val kValNSEC) (ad 0))
                  (dnssecTypeNeqs t ++
                  [ isName n'
                  , resolves nses nsecType zone zone ownerNoSynth (list [dNSEC]) bot (val kValNSEC) (ad 1)
                  , nsecUnsigned ownerNoSynth dNSEC
                  , glue
                  , zone \= zOrg
                  , resolves delegatedT t ownerNoSynth zOrg n' d bot noVal (ad 0) ])
            ]
      T.CNAME ->
        let cname = maybe (error "invariant error") nameTerm (getAliased rrset)
        in foreachM synthesisCases $ \synth -> S.singleton <$> do
          (n', cs) <- synth n
          (t, zOrg, d, kVal, adAnswer, adCNAME, adAlias) <- freshVars7 ("T", "Z_Org", "D", "K_Val", "AD_Answer", "AD_CNAME", "AD_Alias")
          targetAlias <- wildcard
          rann <- rannot r
          return $ Rule rann (resolves roots t rootZ zOrg n' d top kVal adAnswer)
            (cs ++ dnssecTypeNeqs t ++
              [ t \= cnameType
              , zOrg \= referralZone
              , resolves roots cnameType rootZ zone ownerNoSynth (rrsetTerm rs) bot kVal adCNAME
              , resolves roots t rootZ zOrg cname d targetAlias kVal adAlias
              , minTerm adCNAME adAlias adAnswer ])
      T.DNAME ->
        let dname = maybe (error "invariant error") nameTerm (getAliased rrset)
        in S.singleton <$> do
          (l, nTail, t, zOrg, d, kVal, adAnswer, adDNAME, adAlias) <- freshVars9 ("L", "N", "T", "Z_Org", "D", "K_Val", "AD_Answer", "AD_DNAME", "AD_Alias")
          let rewrite = injectLast l . captureListTail nTail
          let n' = rewrite ownerNoSynth
          -- Do not expect wildcard neq constraints on DNAME records
          targetAlias <- wildcard
          rann <- rannot r
          return $ Rule rann (resolves roots t rootZ zOrg n' d top kVal adAnswer)
            (dnssecTypeNeqs t ++
              [ zOrg \= referralZone
              , isName n'
              , resolves roots dnameType rootZ zone ownerNoSynth (rrsetTerm rs) bot kVal adDNAME
              , resolves roots t rootZ zOrg (rewrite dname) d targetAlias kVal adAlias
              , minTerm adDNAME adAlias adAnswer ])
      -- TODO: Check that sigName is the name of the zone containing the record;
      -- does that mean there ex. a corresponding SOA record? Could be, but seems
      -- technically wrong as there could be intermediate SOA records. It could be
      -- that this will be implicitly addressed by the ad(1) resolution of the
      -- DNSKEY record.
      T.RRSIG -> foreachM (map (exceptUnsafe asRRSigData . rtype) $ NE.toList rs) $
        \sig@(RRSIGData cov _ _ _ _ _ _ _ _) ->
        foreachM synthesisCases $ \synth -> do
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
      T.DNSKEY
        | null dnssecKeys -> return S.empty
        | ownerNoSynth /= zone -> error "invariant error"
        | otherwise -> foreachM dnssecKeys $ \rd -> do
            (t, qname, d, signer) <- freshVars4 ("T", "N", "D", "K_Sig")
            rann <- rannot r
            let signedKey = TComplex (DNSKEY rd)
            let validatedBy key = resolves nses t zone zone qname d bot (val key) (ad 1)
            return $ S.singleton $ Rule rann (validatedBy signer)
              [ t \= dnskeyType
              , resolves nses dnskeyType zone zone ownerNoSynth (rrsetTerm rs) bot (val signer) (ad 1)
              , signedKey \= signer
              , validatedBy signedKey ]

compileRRSet :: RootZoneT -> ZoneNSesT -> ZoneNSesT -> STerm -> Bool -> ConstrainedRRSet -> Fresh (S.Set (Rule RComp))
compileRRSet rootZ roots nses zone isReferral rs =
  (<>) <$> resolvableBase nses zone isReferral rs <*> resolvableStep rootZ roots nses zone rs

fromZone :: RootZoneT -> ZoneNSesT -> Zone ConstrainedLabel -> Fresh (S.Set (Rule RComp))
fromZone rootZ roots z = do
    let (z', referrals) = collectReferrals z
    authoritative <- mapM (comp False) (allRRSets z')
    nonAuthoritative <- mapM (comp True) referrals
    return $ mconcat (authoritative ++ nonAuthoritative)
  where
    zoneNSesT :: ZoneNSesT
    zoneNSesT = nsesTerm $ fromMaybe (error "invariant error") (apexNameServers z)

    zoneT :: STerm
    zoneT = nameWithoutSynthesis $ zoneName z

    comp :: Bool -> ConstrainedRRSet -> Fresh (S.Set (Rule RComp))
    comp = compileRRSet rootZ roots zoneNSesT zoneT

compileConfig :: Name String -> [Zone ConstrainedLabel] -> ExceptT String Fresh (S.Set (Rule RComp))
compileConfig rootZoneName zones = do
  (zoneNameT, roots) <- maybe (throwE "no root zone data") return $ do
    z <- find isRootZone zones
    rootsT <- nsesTerm <$> apexNameServers z
    return (nameTerm (toStringName $ zoneName z), rootsT)
  mconcat <$> mapM (lift . fromZone zoneNameT roots) zones
  where
    isRootZone :: Label a => Zone a -> Bool
    isRootZone = (== rootZoneName) . canonicalName . toStringName . zoneName
