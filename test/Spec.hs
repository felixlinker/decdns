module Main (main) where

import Test.Tasty (defaultMain, testGroup)

import qualified Resolvable.UnificationSpec as UnificationSpec
import qualified Resolvable.UnificationTreeSpec as UnificationTreeSpec
import qualified Resolvable.ConsequencesSpec as ConsequencesSpec
import qualified Resolvable.Prolog.CoreSpec as PrologCoreSpec
import qualified Resolvable.Constraint.NeqsSpec as NeqsSpec
import qualified Resolvable.Constraint.StoreSpec as StoreSpec
import qualified Resolvable.Update.DisunificationSpec as DisunificationSpec
-- import qualified Resolvable.Update.RolloutSpec as RolloutSpec
import qualified NameConstraintSpec
import qualified DNS.NameSpec as NameSpec
import qualified DNS.RecordSpec as RecordSpec
import qualified DNS.SEC.VerificationSpec as VerificationSpec
import qualified DNS.DiffSpec as DiffSpec
import qualified DNS.ZoneFileSpec as DNSZoneFileSpec
import qualified DNS.ZoneFile.PrintingSpec as ZoneFilePrintingSpec
import qualified Integration
import qualified DNS.WellformednessSpec as WellformednessSpec
import qualified Parsing.NameSpec as ParsingNameSpec
import qualified Parsing.ZoneFileSpec as ParsingZoneFileSpec
import qualified Util.ListSpec as ListSpec
import qualified Util.BoolSpec as BoolSpec
import qualified Util.GraphSpec as GraphSpec
import qualified Util.TreeSpec as TreeSpec
import qualified Util.FreshSpec as FreshSpec
import qualified Util.FixpointSpec as FixpointSpec
import qualified Resolvable.QueryingSpec as QueryingSpec
import qualified Resolvable.ResolutionSpec as ResolutionSpec

main :: IO ()
main = do
  defaultMain $
    testGroup
      "dns-regressor"
      [ UnificationSpec.tests
      , UnificationTreeSpec.tests
      , ConsequencesSpec.tests
      , PrologCoreSpec.tests
      , DisunificationSpec.tests
      , NameConstraintSpec.tests
      , NameSpec.tests
      , NeqsSpec.tests
      , StoreSpec.tests
      , RecordSpec.tests
      , VerificationSpec.tests
      , DiffSpec.tests
      , DNSZoneFileSpec.tests
      , Integration.tests
      , WellformednessSpec.tests
      , ParsingNameSpec.tests
      , ParsingZoneFileSpec.tests
      , ZoneFilePrintingSpec.tests
      , BoolSpec.tests
      , ListSpec.tests
      , GraphSpec.tests
      , TreeSpec.tests
      , FreshSpec.tests
      , FixpointSpec.tests
      , ResolutionSpec.tests
      , QueryingSpec.tests
      ]
