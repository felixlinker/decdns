module Resolvable.ConsequencesSpec (tests) where

import qualified Data.Set as S
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Resolvable.Consequences
import Resolvable.Prolog.Core
import Resolvable.Resolvability (RComp(..))
import qualified Util.Graph as G
import qualified Util.Container as C
import Util.Fresh (runFresh)

-- | A @resolves@ term whose first argument identifies a predicate.
stage :: STerm -> STerm -> STerm -> STerm
stage k n d = resolves k aType TEmptyList TEmptyList n d bot noVal (ad 0)

program :: [(STerm, [STerm])] -> S.Set (Rule RComp)
program clauses = S.fromList [Rule (RComp i Nothing) h b | (i, (h, b)) <- zip [0..] clauses]

outputs :: [(STerm, [STerm])] -> S.Set (Rule ())
outputs = S.fromList . map toRule . runFresh . immediateConsequences . program

-- | The rule IDs each rule depends on.
dependencies :: [(STerm, [STerm])] -> [(Int, [Int])]
dependencies clauses =
  let ord = resolutionOrder $ program clauses
  in  [(C.key r, map C.key $ S.toList $ G.next ord r) | r <- S.toList (G.elems ord)]

tests :: TestTree
tests = testGroup "Resolvable.Consequences"
  [ testCase "two occurrences of a non-ground fact have independent variables" $
      outputs [(p x one, []), (q one one, [p one one, p two one])] @?=
        S.fromList [fact () (p (TVar "V0") one), fact () (q one one)]
  , testCase "constraints of two occurrences of a constrained fact stay with their variables" $
      outputs [(p x one, [x \= two]), (q y z, [p y one, p z one])] @?=
        S.fromList [Rule () (p v0 one) [v0 \= two], Rule () (q v0 v1) [v0 \= two, v1 \= two]]
  , testCase "a later feasible body match contributes a dependency" $
      dependencies [(p one one, []), (q one one, [p x one, p one one, x \= one])] @?=
        [(0, []), (1, [0])]
  , testCase "infeasible matches contribute no dependency" $
      dependencies [(p one one, []), (q one one, [p x one, x \= one])] @?=
        [(0, []), (1, [])]
  ]
  where
    p = stage (TInt 10)
    q = stage (TInt 20)
    one = TInt 1
    two = TInt 2
    x = TVar "X"
    y = TVar "Y"
    z = TVar "Z"
    v0 = TVar "V0"
    v1 = TVar "V1"
