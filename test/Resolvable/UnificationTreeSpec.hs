module Resolvable.UnificationTreeSpec (tests) where

import qualified Data.Set as S
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck

import Resolvable.Prolog.Core
import Resolvable.Unification
import qualified Resolvable.UnificationTree as UT
import Util.Fresh (evalFresh)

genArg :: Int -> Gen STerm
genArg n = if n <= 0
  then leaf
  else oneof [leaf, genTerm (n - 1)]
  where
      leaf = elements [TVar "X", TVar "Y", TVar "Z", TAtom "a", TAtom "b", TAtom "c"]

genTerm :: Int -> Gen STerm
genTerm n = oneof
    [ TFunctor "g" <$> vectorOf 1 (genArg n)
    , TFunctor "f" <$> vectorOf 3 (genArg n) ]

treeMatches :: STerm -> [(STerm, Int)] -> S.Set Int
treeMatches q = S.fromList . map snd . (\t -> UT.match q t identity) . UT.fromList

naiveMatches :: STerm -> [(STerm, Int)] -> S.Set Int
naiveMatches q =
    let q' = fst $ evalFresh $ runAwayT $ awayT q
    in S.fromList . map snd . filter (unifies q' . fst)

maxDepth :: Int
maxDepth = 5

tests :: TestTree
tests = testGroup "Resolvable.UnificationTree"
  [ testProperty "agrees with unifying every stored term" $
      forAll (genTerm maxDepth) $ \q -> forAll (listOf (genTerm maxDepth)) $ \ts ->
        let indexed = zip ts [0 ..]
        in treeMatches q indexed === naiveMatches q indexed
  ]
