module Resolvable.Util
  ( genTerm ) where

import Test.Tasty.QuickCheck
import Resolvable.Prolog.Core (STerm, Term(..))
import Util.Fresh (runFresh, fresh)

names :: Gen String
names = elements (runFresh $ mapM (const $ fresh "v") ([0..4] :: [Int]))

-- Also generate lists but not other functors
functors :: Gen String
functors = oneof [ return ".", names ]

genTerm :: Gen STerm
genTerm = do
  n <- chooseInt (0, 6)
  go n
  where
    go :: Int -> Gen STerm
    go n
      | n <= 0 = oneof  [ TVar <$> names
                        , TAtom <$> names
                        , TString <$> names
                        ]
      | otherwise =
        let rec = go (n - 1)
        in  oneof [ go 0, TFunctor <$> functors <*> genList rec ]

    genList :: Gen STerm -> Gen [STerm]
    genList g = do
      k <- chooseInt (0, 3)
      vectorOf k g
