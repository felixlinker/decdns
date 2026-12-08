module Integration (tests) where

import Control.Monad (forM_)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (runExceptT, runExcept, except)
import System.FilePath ((</>))

import DNS.Name (Name, root)
import DNS.NameSpec (mkName)
import qualified DNS.RecordType as RT
import DNS.Wellformedness (zoneWellformed)
import DNS.ZoneFile (Zone)
import NameConstraint (ConstrainedLabel)
import Parsing (parseZoneFiles)
import Resolvable.Consequences
import qualified Resolvable.Constraint.Store as Store
import Resolvable.Prolog.Core
import Resolvable.Resolvability (compileConfig)
import Resolvable.Update.Disunification (computeRegressions)
import qualified Resolvable.Unification as U
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))
import Util.Fresh (Fresh, runFresh, runFreshT)
import Util.Monad (failLeft)
import Data.Maybe (fromMaybe)
import Resolvable.Unification (away)

tests :: TestTree
tests = testGroup "Examples"
  [ testGroup "resolvability" $ map exampleConfigTest exampleConfigs
  , testCase "signed facts have fully reduced constraints" $ do
      results <- resolvableQueries cnameSigned
      forM_ results $ \(Fact _ constraints) ->
        map Store.toBody (Store.simplify constraints)
          @?= [Store.toBody constraints]
  , testGroup "regressions"
      [ testCase "unchanged configuration has no regressions" $
          regressionTest cnameBase cnameBase [] [regression wc wc wc]
      , testCase "base to broken has expected unsigned regression facts" $
          regressionTest cnameBase cnameBroken
            [ regression (gr RT.A) (gr aCom) resolvableNoValidate
            , regression (gr RT.A) (gr bCom) resolvableNoValidate ]
            [ regression (gr RT.A) (gr aCom) resolvableValidate ]
      , testCase "cyclic-zones loses root access but preserves direct zone access" $
          regressionTest cyclicZonesOld cyclicZonesNew
            [ regression (gr RT.TXT) (gr exampleCom) resolvableNoValidate ]
            []
      , testCase "deleg-inconsistency loses parent access and the removed child address" $
          regressionTest delegInconsistencyOld delegInconsistencyNew
            [ regression (gr RT.A) (gr aCom) resolvableNoValidate
            , regression (gr RT.A) (gr bCom) resolvableNoValidate ]
            []
      , testCase "denic loses only validation using the missing keys" $
          regressionTest denicOld denicNew
            [ regression (gr RT.A) (gr nsADe) resolvableValidate
            , regression (gr RT.A) (gr nsBDe) resolvableValidate
            , regression (gr RT.TXT) (gr aDe) resolvableValidate
            , regression (gr RT.TXT) (gr bDe) resolvableValidate
            , regression (gr RT.A) (gr xDe) resolvableValidate
            , regression (gr RT.A) (gr yDe) resolvableValidate ]
            [ regression wc wc resolvableNoValidate
            , regression wc (gr cDe) wc
            , regression wc (gr zDe) wc ]
      , testCase "lame-deleg loses the old zone from both starting zones" $
          regressionTest lameDelegOld lameDelegNew
            [ regression (gr RT.TXT) (gr exampleNet) wc ]
            [ regression wc (gr exampleCom) wc ]
      , testCase "no-glue loses root access" $
          regressionTest noGlueOld noGlueNew
            [ regression (gr RT.TXT) (gr exampleNet) wc ]
            []
      , testCase "rewrite-blackholing loses the target and both aliases" $
          regressionTest rewriteBlackholingOld rewriteBlackholingNew
            [ regression (gr RT.TXT) (gr exampleCom) wc
            , regression (gr RT.TXT) (gr aNet) wc
            , regression (gr RT.TXT) (gr bNet) wc ]
            []
      , testCase "rewrite-loop loses both names in the loop" $
          regressionTest rewriteLoopOld rewriteLoopNew
            [ regression (gr RT.TXT) (gr exampleCom) wc
            , regression (gr RT.TXT) (gr aNet) wc ]
            []
      , testCase "wildcard-shadowing" $
          regressionTest wildcardShadowingOld wildcardShadowingNew
            [ regression (gr RT.A) (gr aGtldServers) resolvableNoValidate
            , regression (gr RT.TXT) (gr exampleCom) resolvableNoValidate ]
            [ regression Nothing (gr nsNet) resolvableNoValidate ]
      , testCase "incomplete-zone-cut" $
          regressionTest incompleteZoneCutOld incompleteZoneCutNew
            [ regression (gr RT.A) (gr aCom) resolvableNoValidate
            , regression (gr RT.TXT) (gr bCom) resolvableNoValidate ]
            [ regression Nothing (gr exampleCom) resolvableNoValidate ]
      , testCase "wildcard to DNAME can have regressions" $
          regressionTest shortLongWildcard shortLongDNAME
            [ regression wc (gr longShort) wc ]
            [ regression wc (gr shortShort) wc ]
      , testCase "moving wildcard regressions." $
          regressionTest moveDownSingle moveDownDouble
            [ regression wc (gr aSub) wc ]
            [ regression wc (gr aSubSub) wc ]
      ]
  ]

-- Zone file paths are relative to examples/configName.
-- The root zone identifies the NS RRSet used as starting servers.
data ExampleConfig = ExampleConfig
  { configName :: FilePath
  , configRootZone :: Name String
  , configFiles :: [FilePath]
  , expectedQueries :: [STerm]
  , unexpectedQueries :: [STerm]
  }

exampleConfigs :: [ExampleConfig]
exampleConfigs =
  [ cnameBase
  , cnameNew
  , cnameBroken
  , cnamePartiallySigned
  , cnameSigned
  , cnameSignedNonZoneKey
  , cnamePartiallySignedNsec3
  , cnamePartiallySignedNsec3Oo
  , cnameSignedNsec3
  , dnssecNs
  , nsSelfDeleg
  , nsSubSelfDeleg
  , dnameLoopNonEmpty
  , cnameSignedNew
  , dnssecTxt
  , dnssecCnameAttack
  , dnssecCnameUnsigned
  , dnssecWildcard
  , nsLoop
  , nsAddrAlias
  , cnameLoop
  , dnameLoopEmpty
  , dnameMappedDelegation
  , leafUnsigned
  , nestedUnsigned
  , dnameSequence
  , sibblings
  , google
  , wildcardShadowingOld
  , wildcardShadowingNew
  , wildcardCname
  , incompleteZoneCutOld
  , incompleteZoneCutNew
  ]

wc :: Maybe a
wc = Nothing

gr :: a -> Maybe a
gr = Just

validate :: Maybe STerm
validate = Just (val $ TVar "ValKey")

resolvableValidate :: Maybe STerm
resolvableValidate = Just top

noValidate :: Maybe STerm
noValidate = Just noVal

resolvableNoValidate :: Maybe STerm
resolvableNoValidate = Just bot

ad0 :: Maybe STerm
ad0 = Just $ ad 0

ad1 :: Maybe STerm
ad1 = Just $ ad 1

cnameBase :: ExampleConfig
cnameBase =
  ExampleConfig
    "cname/base"
    com
    ["ns.com.", "ns.b.com."]
    [ query wc wc wc wc wc
    , query wc (gr RT.A) (gr aCom) noValidate ad0
    , query (gr com) wc (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) wc noValidate ad0
    , query (gr com) (gr RT.A) (gr aCom) wc ad0
    , query (gr com) (gr RT.A) (gr aCom) noValidate wc
    , query (gr com) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.CNAME) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.NS) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.NS) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.SOA) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.SOA) (gr bCom) noValidate ad0
    , query (gr bCom) (gr RT.A) (gr bCom) noValidate ad0 ]
    [ query (gr com) (gr RT.TXT) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr aCom) validate ad1
    , query (gr com) (gr RT.A) (gr bCom) validate ad1
    , query (gr com) (gr RT.CNAME) (gr aCom) validate ad1
    , query (gr com) (gr RT.NS) (gr bCom) validate ad1
    , query (gr bCom) (gr RT.A) (gr bCom) validate ad1
    , query (gr com) (gr RT.NS) (gr com) validate ad1
    , query (gr bCom) (gr RT.NS) (gr bCom) validate ad1 ]

cnameNew :: ExampleConfig
cnameNew =
  ExampleConfig
    "cname/new"
    com
    ["ns.com."]
    [ query (gr com) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr nsBCom) noValidate ad0
    , query (gr com) (gr RT.SOA) (gr com) noValidate ad0 ]
    [ query (gr com) (gr RT.CNAME) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.NS) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.NS) (gr com) validate ad1 ]

cnameBroken :: ExampleConfig
cnameBroken =
  ExampleConfig
    "cname/broken"
    com
    ["ns.com."]
    [ query (gr com) (gr RT.CNAME) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.SOA) (gr com) noValidate ad0 ]
    [ query (gr com) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.NS) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.NS) (gr com) validate ad1 ]

cnamePartiallySigned :: ExampleConfig
cnamePartiallySigned =
  ExampleConfig
    "cname/partially-signed"
    com
    ["ns.com.", "ns.b.com."]
    [ query (gr com) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.CNAME) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.DNSKEY) (gr com) noValidate ad0
    , query (gr com) (gr RT.NSEC) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) validate ad0
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad0 ]
    [ query (gr com) (gr RT.TXT) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) validate ad1
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad1
    , query (gr com) (gr RT.DS) (gr bCom) validate ad1
    , query (gr bCom) (gr RT.NS) (gr bCom) validate ad1 ]

cnameSigned :: ExampleConfig
cnameSigned =
  ExampleConfig
    "cname/signed"
    com
    ["ns.com.", "ns.b.com."]
    [ query (gr com) (gr RT.A) (gr bCom) validate ad1
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad1
    , query (gr com) (gr RT.DS) (gr bCom) validate ad1
    , query (gr com) (gr RT.A) (gr aCom) validate ad1
    , query (gr com) (gr RT.CNAME) (gr aCom) validate ad1
    , query (gr com) (gr RT.DNSKEY) (gr com) validate ad1
    , query (gr com) (gr RT.DNSKEY) (gr bCom) validate ad1 ]
    [ query (gr com) (gr RT.TXT) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) validate ad0
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad0 ]

cnameSignedNonZoneKey :: ExampleConfig
cnameSignedNonZoneKey =
  ExampleConfig
    "cname/signed-non-zone-key"
    com
    ["ns.com.", "ns.b.com."]
    [ query (gr com) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.CNAME) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.DNSKEY) (gr com) noValidate ad0
    , query (gr com) (gr RT.DNSKEY) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.DS) (gr bCom) noValidate ad0 ]
    [ query (gr com) (gr RT.TXT) (gr aCom) noValidate ad0 ]

cnamePartiallySignedNsec3 :: ExampleConfig
cnamePartiallySignedNsec3 =
  ExampleConfig
    "cname/partially-signed-nsec3"
    com
    ["ns.com.", "ns.b.com."]
    [ query (gr com) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.CNAME) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.DNSKEY) (gr com) noValidate ad0
    , query (gr com) (gr RT.NSEC3PARAM) (gr com) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) validate ad0
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad0 ]
    [ query (gr com) (gr RT.TXT) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) validate ad1
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad1
    , query (gr com) (gr RT.DS) (gr bCom) validate ad1
    , query (gr bCom) (gr RT.NS) (gr bCom) validate ad1 ]

cnamePartiallySignedNsec3Oo :: ExampleConfig
cnamePartiallySignedNsec3Oo =
  ExampleConfig
    "cname/partially-signed-nsec3-oo"
    com
    ["ns.com.", "ns.b.com."]
    [ query (gr com) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.CNAME) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.DNSKEY) (gr com) noValidate ad0
    , query (gr com) (gr RT.NSEC3PARAM) (gr com) noValidate ad0 ]
    [ query (gr com) (gr RT.TXT) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) validate ad0
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad0
    , query (gr com) (gr RT.A) (gr bCom) validate ad1
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad1
    , query (gr com) (gr RT.DS) (gr bCom) validate ad1
    , query (gr bCom) (gr RT.NS) (gr bCom) validate ad1 ]

cnameSignedNsec3 :: ExampleConfig
cnameSignedNsec3 =
  ExampleConfig
    "cname/signed-nsec3"
    com
    ["ns.com.", "ns.b.com."]
    [ query (gr com) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.CNAME) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.DNSKEY) (gr com) noValidate ad0
    , query (gr com) (gr RT.DNSKEY) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.DS) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.NSEC3PARAM) (gr com) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) validate ad1
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad1
    , query (gr com) (gr RT.DS) (gr bCom) validate ad1
    , query (gr com) (gr RT.A) (gr aCom) validate ad1
    , query (gr com) (gr RT.CNAME) (gr aCom) validate ad1
    , query (gr com) (gr RT.DNSKEY) (gr com) validate ad1
    , query (gr com) (gr RT.DNSKEY) (gr bCom) validate ad1 ]
    [ query (gr com) (gr RT.TXT) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) validate ad0
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad0 ]

dnssecNs :: ExampleConfig
dnssecNs =
  ExampleConfig
    "dnssec/ns"
    exampleZone
    ["example."]
    [ query (gr exampleZone) (gr RT.NS) (gr exampleZone) noValidate ad0
    , query (gr exampleZone) (gr RT.NS) (gr exampleZone) validate ad1 ]
    []

nsSelfDeleg :: ExampleConfig
nsSelfDeleg =
  ExampleConfig
    "ns/self-deleg"
    com
    ["com.", "sub.a.com."]
    [ query (gr com) (gr RT.NS) (gr com) noValidate ad0
    , query (gr com) (gr RT.SOA) (gr com) noValidate ad0
    , query (gr com) (gr RT.A) (gr nsCom) noValidate ad0
    , query (gr com) (gr RT.NS) (gr subACom) noValidate ad0
    , query (gr com) (gr RT.SOA) (gr subACom) noValidate ad0
    , query (gr com) (gr RT.A) (gr subACom) noValidate ad0 ]
    [ query (gr com) (gr RT.TXT) (gr subACom) noValidate ad0
    , query (gr com) (gr RT.NS) (gr com) validate ad1
    , query (gr subACom) (gr RT.NS) (gr subACom) validate ad1 ]

nsSubSelfDeleg :: ExampleConfig
nsSubSelfDeleg =
  ExampleConfig
    "ns/sub-self-deleg"
    dnsRoot
    ["root", "net.", "root.net."]
    [ query (gr dnsRoot) (gr RT.NS) (gr dnsRoot) noValidate ad0
    , query (gr dnsRoot) (gr RT.SOA) (gr dnsRoot) noValidate ad0
    , query (gr dnsRoot) (gr RT.NS) (gr net) noValidate ad0
    , query (gr dnsRoot) (gr RT.A) (gr nsNet) noValidate ad0
    , query (gr net) (gr RT.NS) (gr net) noValidate ad0
    , query (gr net) (gr RT.SOA) (gr net) noValidate ad0
    , query (gr net) (gr RT.NS) (gr rootNet) noValidate ad0
    , query (gr net) (gr RT.A) (gr rootNet) noValidate ad0
    , query (gr dnsRoot) (gr RT.NS) (gr rootNet) noValidate ad0
    , query (gr dnsRoot) (gr RT.SOA) (gr rootNet) noValidate ad0
    , query (gr dnsRoot) (gr RT.A) (gr rootNet) noValidate ad0
    , query (gr net) (gr RT.A) (gr subRootNet) noValidate ad0 ]
    [ query (gr dnsRoot) (gr RT.TXT) (gr subRootNet) noValidate ad0
    , query (gr dnsRoot) (gr RT.NS) (gr dnsRoot) validate ad1
    , query (gr net) (gr RT.NS) (gr net) validate ad1
    , query (gr rootNet) (gr RT.NS) (gr rootNet) validate ad1 ]

dnameLoopNonEmpty :: ExampleConfig
dnameLoopNonEmpty =
  ExampleConfig
    "dname/loop-non-empty"
    com
    ["ns.net."]
    [ query (gr com) (gr RT.TXT) (gr aSubSubSubCom) noValidate ad0 ]
    [ query (gr com) (gr RT.NS) (gr com) validate ad1 ]

cnameSignedNew :: ExampleConfig
cnameSignedNew =
  ExampleConfig
    "cname/signed-new" com ["ns.com."]
    [ query (gr com) (gr RT.A) (gr aCom) validate ad1
    , query (gr com) (gr RT.A) (gr bCom) validate ad1
    , query (gr com) (gr RT.A) (gr nsBCom) validate ad1
    , query (gr com) (gr RT.DNSKEY) (gr com) validate ad1 ]
    -- The wildcard cannot synthesize an answer at an existing owner.
    [ query (gr com) (gr RT.A) (gr com) noValidate ad0 ]

dnssecTxt :: ExampleConfig
dnssecTxt =
  ExampleConfig
    "dnssec/txt" com ["ns.com."]
    [ query (gr com) (gr RT.TXT) (gr com) validate ad1 ]
    []

dnssecCnameAttack :: ExampleConfig
dnssecCnameAttack =
  ExampleConfig
    "dnssec/cname-attack" dnsRoot ["root", "com.", "net."]
    []
    [ query wc (gr RT.TXT) (gr exampleCom) validate wc
    , query wc (gr RT.TXT) (gr exampleNet) validate wc ]

dnssecCnameUnsigned :: ExampleConfig
dnssecCnameUnsigned =
  ExampleConfig
    "dnssec/cname-unsigned" dnsRoot ["root", "com.", "net."]
    [ query wc (gr RT.TXT) (gr exampleCom) validate ad0
    , query wc (gr RT.TXT) (gr exampleNet) validate ad0 ]
    [ query wc (gr RT.TXT) (gr exampleCom) validate ad1
    , query wc (gr RT.TXT) (gr exampleNet) validate ad1 ]

dnssecWildcard :: ExampleConfig
dnssecWildcard =
  ExampleConfig
    "dnssec/wildcard" com ["ns.com."]
    [ query (gr com) (gr RT.A) (gr aCom) validate ad1
    , query (gr com) (gr RT.A) (gr xWildcardCom) validate ad1 ]
    [ query (gr com) (gr RT.A) (gr com) noValidate ad0 ]

nsLoop :: ExampleConfig
nsLoop =
  ExampleConfig
    "ns/loop" dnsRoot ["ns.com.", "root.net."]
    []
    [ query (gr dnsRoot) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr dnsRoot) (gr RT.NS) (gr dnsRoot) validate ad1 ]

nsAddrAlias :: ExampleConfig
nsAddrAlias =
  ExampleConfig
    "ns/ns-alias" dnsRoot ["root", "com.", "net."]
    [ query (gr dnsRoot) (gr RT.A) (gr nsComCom) wc wc ]
    [ query (gr dnsRoot) (gr RT.TXT) (gr exampleNet) wc wc ]

cnameLoop :: ExampleConfig
cnameLoop =
  ExampleConfig
    "cname/loop" com ["ns.com."]
    [ query (gr com) (gr RT.CNAME) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.CNAME) (gr bCom) noValidate ad0]
    [ query (gr com) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr com) (gr RT.A) (gr bCom) noValidate ad0
    , query (gr com) (gr RT.NS) (gr com) validate ad1 ]

dnameLoopEmpty :: ExampleConfig
dnameLoopEmpty =
  ExampleConfig
    "dname/loop-empty" com ["ns.net."]
    [ query (gr com) (gr RT.DNAME) (gr aaaaCom) noValidate ad0 ]
    [ query (gr com) (gr RT.A) (gr aaaaCom) noValidate ad0 ]

dnameMappedDelegation :: ExampleConfig
dnameMappedDelegation =
  ExampleConfig "dname/mapped-delegation" fnniFnniNet ["zone"]
    [ query wc (gr RT.SOA) (gr fnniFnniFnniFnniNet) wc wc ]
    []

leafUnsigned :: ExampleConfig
leafUnsigned =
  ExampleConfig "ns/leaf-unsigned" dnsRoot ["root", "example", "sub.example"]
    [ query wc (gr RT.TXT) (gr subExample) validate ad0 ]
    [ query wc (gr RT.TXT) (gr subExample) validate ad1 ]

nestedUnsigned :: ExampleConfig
nestedUnsigned =
  ExampleConfig "ns/nested-unsigned" dnsRoot ["root", "example", "sub.example"]
    [ query (gr dnsRoot) (gr RT.TXT) (gr subExample) validate ad0 ]
    [ query (gr subExample) wc (gr subExample) wc ad1
    , query wc (gr RT.TXT) (gr subExample) wc ad1 ]

dnameSequence :: ExampleConfig
dnameSequence =
  ExampleConfig "dname/sequence" dnsRoot ["zone"]
    [ query wc (gr RT.DNAME) (gr labelA) wc wc
    , query wc (gr RT.TXT) (gr xLabelA) wc wc ]
    [ query wc (gr RT.TXT) (gr xA) wc wc ]

sibblings :: ExampleConfig
sibblings =
  ExampleConfig "ns/sibblings" dnsRoot ["root", "example", "a.example", "b.example"]
    [ query (gr dnsRoot) (gr RT.TXT) (gr aExample) wc wc
    , query (gr dnsRoot) (gr RT.TXT) (gr bExample) wc wc ]
    []

google :: ExampleConfig
google =
  ExampleConfig "real/google" dnsRoot ["root", "com", "google.com"]
    [ query (gr dnsRoot) (gr RT.A) (gr googleCom) wc wc ]
    []

cyclicZonesOld :: ExampleConfig
cyclicZonesOld =
  ExampleConfig "misconfigs/cyclic-zones/old" dnsRoot ["root", "com.", "net."] [] []

cyclicZonesNew :: ExampleConfig
cyclicZonesNew =
  ExampleConfig "misconfigs/cyclic-zones/new" dnsRoot ["root", "com.", "net."] [] []

delegInconsistencyOld :: ExampleConfig
delegInconsistencyOld =
  ExampleConfig "misconfigs/deleg-inconsistency/old" com ["com.", "b.com."] [] []

delegInconsistencyNew :: ExampleConfig
delegInconsistencyNew =
  ExampleConfig "misconfigs/deleg-inconsistency/new" com ["com.", "b.com."] [] []

denicOld :: ExampleConfig
denicOld =
  ExampleConfig "misconfigs/denic/old" de ["de", "a.de", "b.de", "c.de"] [] []

denicNew :: ExampleConfig
denicNew =
  ExampleConfig "misconfigs/denic/new" de ["de", "a.de", "b.de", "c.de"] [] []

lameDelegOld :: ExampleConfig
lameDelegOld =
  ExampleConfig "misconfigs/lame-deleg/old" dnsRoot ["root", "net."] [] []

lameDelegNew :: ExampleConfig
lameDelegNew =
  ExampleConfig "misconfigs/lame-deleg/new" dnsRoot ["root", "com."] [] []

noGlueOld :: ExampleConfig
noGlueOld =
  ExampleConfig "misconfigs/no-glue/old" dnsRoot ["root", "net."] [] []

noGlueNew :: ExampleConfig
noGlueNew =
  ExampleConfig "misconfigs/no-glue/new" dnsRoot ["root", "net."] [] []

rewriteBlackholingOld :: ExampleConfig
rewriteBlackholingOld =
  ExampleConfig "misconfigs/rewrite-blackholing/old" dnsRoot ["root", "com.", "net."] [] []

rewriteBlackholingNew :: ExampleConfig
rewriteBlackholingNew =
  ExampleConfig "misconfigs/rewrite-blackholing/new" dnsRoot ["root", "com.", "net."] [] []

rewriteLoopOld :: ExampleConfig
rewriteLoopOld =
  ExampleConfig "misconfigs/rewrite-loop/old" dnsRoot ["root", "com.", "net."] [] []

rewriteLoopNew :: ExampleConfig
rewriteLoopNew =
  ExampleConfig "misconfigs/rewrite-loop/new" dnsRoot ["root", "com.", "net."] [] []

wildcardShadowingOld, wildcardShadowingNew :: ExampleConfig
wildcardShadowingOld =
  ExampleConfig "misconfigs/wildcard-shadowing/old" dnsRoot ["root", "com.", "net."]
    [ query (gr dnsRoot) (gr RT.TXT) (gr exampleCom) noValidate ad0
    , query (gr dnsRoot) (gr RT.A) (gr aGtldServers) noValidate ad0 ]
    []
wildcardShadowingNew =
  ExampleConfig "misconfigs/wildcard-shadowing/new" dnsRoot ["root", "com.", "net."]
    [ query (gr dnsRoot) (gr RT.A) (gr nsNet) noValidate ad0 ]
    [ query (gr dnsRoot) (gr RT.A) (gr aGtldServers) Nothing Nothing
    , query (gr dnsRoot) (gr RT.TXT) (gr exampleCom) Nothing Nothing ]

wildcardCname :: ExampleConfig
wildcardCname =
  ExampleConfig "wildcards/cname" dnsRoot ["root"]
    [ query (gr dnsRoot) (gr RT.TXT) (gr aSub) noValidate ad0 ]
    [ query Nothing (gr RT.TXT) (gr tooLongWildcardName) Nothing Nothing ]

incompleteZoneCutOld, incompleteZoneCutNew :: ExampleConfig
incompleteZoneCutOld =
  ExampleConfig "misconfigs/incomplete-zone-cut/old" dnsRoot ["root"]
    [ query (gr dnsRoot) (gr RT.TXT) (gr exampleCom) noValidate ad0
    , query (gr dnsRoot) (gr RT.A) (gr aCom) noValidate ad0
    , query (gr dnsRoot) (gr RT.TXT) (gr bCom) noValidate ad0 ]
    []
incompleteZoneCutNew =
  ExampleConfig "misconfigs/incomplete-zone-cut/new" dnsRoot ["root", "com."]
    [ query (gr dnsRoot) (gr RT.TXT) (gr exampleCom) noValidate ad0
    , query (gr dnsRoot) (gr RT.SOA) (gr com) noValidate ad0 ]
    [ query (gr dnsRoot) (gr RT.A) (gr aCom) Nothing Nothing
    , query (gr dnsRoot) (gr RT.TXT) (gr bCom) Nothing Nothing ]

shortLongWildcard :: ExampleConfig
shortLongWildcard =
  ExampleConfig "dname/wildcard-to-dname/old" dnsRoot ["root"] [] []

shortLongDNAME :: ExampleConfig
shortLongDNAME =
  ExampleConfig "dname/wildcard-to-dname/new" dnsRoot ["root"] [] []

moveDownSingle, moveDownDouble :: ExampleConfig
moveDownSingle =
  ExampleConfig "wildcards/move-down" dnsRoot ["single"] [] []
moveDownDouble =
  ExampleConfig "wildcards/move-down" dnsRoot ["double"] [] []

dnsRoot, com, net, de, exampleZone, aExample, bExample, aCom, bCom, aaaaCom, subACom, aSubSubSubCom, xWildcardCom :: Name String
rootNet, subRootNet, nsCom, nsBCom, nsNet, fnniFnniNet, fnniFnniFnniFnniNet, subExample :: Name String
labelA, xA, xLabelA :: Name String
exampleCom, exampleNet, aNet, bNet :: Name String
aDe, bDe, cDe, nsADe, nsBDe, xDe, yDe, zDe :: Name String
nsComCom, googleCom, aGtldServers, short, long, longShort, shortShort :: Name String
aSub, aSubSub :: Name String
aSub = mkName ["a", "sub", ""]
aSubSub = mkName ["a", "sub", "sub", ""]
tooLongWildcardName :: Name String
tooLongWildcardName = mkName $ replicate 4 (replicate 63 'x') ++ ["sub", ""]
dnsRoot = root
com = mkName ["com", ""]
net = mkName ["net", ""]
de = mkName ["de", ""]
exampleZone = mkName ["example", ""]
aExample = mkName ["a", "example", ""]
bExample = mkName ["b", "example", ""]
aCom = mkName ["a", "com", ""]
bCom = mkName ["b", "com", ""]
aaaaCom = mkName ["a", "a", "a", "a", "com", ""]
subACom = mkName ["sub", "a", "com", ""]
aSubSubSubCom = mkName ["a", "sub", "sub", "sub", "com", ""]
xWildcardCom = mkName ["x", "*", "com", ""]
rootNet = mkName ["root", "net", ""]
subRootNet = mkName ["sub", "root", "net", ""]
nsCom = mkName ["ns", "com", ""]
nsBCom = mkName ["ns", "b", "com", ""]
nsNet = mkName ["ns", "net", ""]
fnniFnniNet = mkName ["fnni", "fnni", "net", ""]
fnniFnniFnniFnniNet = mkName ["fnni", "fnni", "fnni", "fnni", "net", ""]
subExample = mkName ["sub", "example", ""]
labelA = mkName ["_label", "a", ""]
xA = mkName ["x", "a", ""]
xLabelA = mkName ["x", "_label", "a", ""]
exampleCom = mkName ["example", "com", ""]
exampleNet = mkName ["example", "net", ""]
aNet = mkName ["a", "net", ""]
bNet = mkName ["b", "net", ""]
aDe = mkName ["a", "de", ""]
bDe = mkName ["b", "de", ""]
cDe = mkName ["c", "de", ""]
nsADe = mkName ["ns", "a", "de", ""]
nsBDe = mkName ["ns", "b", "de", ""]
xDe = mkName ["x", "de", ""]
yDe = mkName ["y", "de", ""]
zDe = mkName ["z", "de", ""]
nsComCom = mkName ["ns-com", "com", ""]
googleCom = mkName ["google", "com", ""]
aGtldServers = mkName ["a", "gtld-servers", "net", ""]
short = mkName ["short", ""]
long = mkName ["loooooooooooooooooooooooooooooooooooooooooooooooooooooooooooong", ""]
longShort = mkName $ replicate n "x" ++ ["short", ""]
  where
    -- Technically subtracting length of root label twice, but is okay becase
    -- the lo...ong label is long enough.
    n = (255 - minNameLength (nameTerm short)) `div` 2
shortShort = mkName $ replicate n "x" ++ ["short", ""]
  where
    -- Technically subtracting length of root label twice, but is okay becase
    -- the lo...ong label is long enough.
    n = (255 - minNameLength (nameTerm long) - minNameLength (nameTerm short)) `div` 2

exampleConfigTest :: ExampleConfig -> TestTree
exampleConfigTest config = withResource (resolvableQueries config) (const $ return ()) $ \consequences ->
  testGroup (configName config)
    [ testCase ((if expected then "has solution: " else "has no solution: ") ++ show (replace shortenLabel term))
        (consequences >>= assertMatch expected term)
    | (expected, terms) <- [(True, expectedQueries config), (False, unexpectedQueries config)]
    , term <- terms
    ]
  where
    shortenLabel (TAtom label) =
      let len = length label
      in TAtom $ if len > 20
          then take 3 label ++ "..." ++ drop (len - 3) label
          else label
    shortenLabel term = term

assertMatch :: Foldable t => Bool -> STerm -> t Fact -> Assertion
assertMatch expected term facts =
  assertBool (show term ++ if expected then " had no matching fact" else " unexpectedly matched a fact")
    (any (coversTerm term) facts == expected)

coversTerm :: STerm -> Fact -> Bool
coversTerm t f = maybe False fst $ (`runFreshT` 0) $ do
  (expected, _) <- away t
  Fact actual constraints <- awayF f
  u <- lift $ U.unify actual expected
  return $ fromMaybe False $ Store.solve (Store.simplify (U.apply u constraints))

query :: Maybe (Name String) -> Maybe RT.Type -> Maybe (Name String) -> Maybe STerm -> Maybe STerm -> STerm
query mZone mRtype mQname mVerification mAuth = runFresh $ do
  servers <- wildcard
  (zone, rtype, qname, ver, auth) <- queryTerms mZone mRtype mQname mVerification mAuth
  orgZone <- wildcard
  dat <- wildcard
  alias <- wildcard
  return $ resolves servers rtype zone orgZone qname dat alias ver auth

regression :: Maybe RT.Type -> Maybe (Name String) -> Maybe STerm -> STerm
regression mRtype mQname mVerification = runFresh $ do
  (_, rtype, qname, ver, _) <- queryTerms Nothing mRtype mQname mVerification Nothing
  return $ resolvable rtype qname ver

queryTerms :: Maybe (Name String) -> Maybe RT.Type -> Maybe (Name String) -> Maybe STerm -> Maybe STerm
           -> Fresh (STerm, STerm, STerm, STerm, STerm)
queryTerms mZone mRtype mQname mVerification mAuth = do
  zone <- maybe wildcard (return . nameTerm) mZone
  rtype <- maybe wildcard (return . ttypeTerm) mRtype
  qname <- maybe wildcard (return . nameTerm) mQname
  ver <- maybe wildcard return mVerification
  auth <- maybe wildcard return mAuth
  return (zone, rtype, qname, ver, auth)

resolvableQueries :: ExampleConfig -> IO [Fact]
resolvableQueries config = do
  (roots, zones) <- loadConfig config
  failLeft $ runFresh $ runExceptT $ do
    rules <- compileConfig roots zones
    lift $ immediateConsequences rules

loadConfig :: ExampleConfig -> IO (Name String, [Zone ConstrainedLabel])
loadConfig config = do
  parsed <- parseZoneFiles zoneWellformed (map (directory </>) (configFiles config))
  let issues = map snd parsed
  if all null issues then
    return (configRootZone config, map fst parsed)
  else
    let errs = filter (not . null . snd) $ zip (configFiles config) issues
    in  fail $ unlines ["the following well-formedness errors were encountered", show errs]
  where
    directory = "examples" </> configName config

regressionTest :: ExampleConfig -> ExampleConfig -> [STerm] -> [STerm] -> Assertion
regressionTest oldConfig newConfig expected unexpected = do
  (oldRoots, oldZones) <- loadConfig oldConfig
  (newRoots, newZones) <- loadConfig newConfig
  regressions <- failLeft $ runFresh $ runExceptT $ do
    oldRules <- compileConfig oldRoots oldZones
    newRules <- compileConfig newRoots newZones
    oldFacts <- lift $ allResolvable oldRoots <$> immediateConsequences oldRules
    newFacts <- lift $ allResolvable newRoots <$> immediateConsequences newRules
    except $ runExcept $ computeRegressions oldFacts newFacts
  forM_ expected $ \term -> assertMatch True term regressions
  forM_ unexpected $ \term -> assertMatch False term regressions
