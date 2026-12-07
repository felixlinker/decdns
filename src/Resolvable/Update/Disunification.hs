{-# LANGUAGE ViewPatterns #-}
module Resolvable.Update.Disunification
  ( withouts
  , computeRegressions
  , constraintClosed ) where

import Control.Monad (guard, unless)
import Control.Monad.Trans.Except (ExceptT, throwE)
import Data.List (nub)
import qualified Data.IntMap.Strict as IM
import qualified Data.Set as S

import qualified Resolvable.Constraint.Store as Store
import Resolvable.Consequences
import qualified Resolvable.Unification as U
import qualified Resolvable.UnificationTree as UT
import Resolvable.Prolog.Core
import Util.Fresh (runFresh)

unifySimplified :: Fact -> Fact -> Maybe U.Unifier
unifySimplified f1 f2 = do
  u <- U.unify f1 f2
  guard $ not $ null $ applySimplify u f1
  return u

extendUnif :: U.Unify a => U.Unifier -> a -> a -> Maybe U.Unifier
extendUnif u t1 t2 = U.extendUnifier t1 t2 u

disunify :: Fact -> Fact -> [Fact]
-- Rename facts away from one another to avoid capture
disunify l r = runFresh $ aux <$> awayF l <*> awayF r
  where
    aux :: Fact -> Fact -> [Fact]
    aux base@(Fact tB st) neg@(Fact tN (Store.CStore negNeqs negCs)) =
      -- If the two facts to not unify, there is no thing to subtract.
      maybe [base] negCases (unifySimplified base neg)
      where
        -- If they unify, there are two cases. Either, the heads don't unify, or
        -- the heads unify but one of the constraints is false.
        negCases :: U.Unifier -> [Fact]
        negCases u = notUnified ++ notConstraints u

        notUnified :: [Fact]
        notUnified =
          let c = TForAll (nub $ varNames tN) (tB \= tN)
          in  maybe undefined (map (Fact tB) . Store.simplify) (Store.add st c)

        notConstraints :: U.Unifier -> [Fact]
        notConstraints u =
              concatMap (maybe [] (`applySimplify` base) . uncurry (extendUnif u) . U.apply u) negNeqs
          ++  concatMap (maybe [] (applySimplify u . Fact tB) . Store.add st . nott) negCs

withouts :: Fact -> [Fact] -> [Fact]
withouts q = foldr (\nq -> concatMap (`disunify` nq)) [q]

computeRegressions :: Monad m => S.Set Fact -> S.Set Fact -> ExceptT String m (S.Set Fact)
computeRegressions (S.toList -> resOld) (S.toList -> resNew) = do
  unless (all constraintClosed resOld) $
    throwE "old facts are not constraint-closed"
  unless (all constraintClosed resNew) $
    throwE "new facts are not constraint-closed"
  return $ S.fromList $ concatMap (\f -> withouts f (candidates f)) resOld
  where
    indexed :: IM.IntMap Fact
    indexed = IM.fromList (zip [0 ..] resNew)

    heads :: UT.Tree Int
    heads = UT.fromList [ (t, i) | (i, Fact t _) <- IM.toList indexed ]

    candidates :: Fact -> [Fact]
    candidates (Fact t _) =
      map ((indexed IM.!) . snd) (UT.match (UT.renameApart t) heads U.identity)

constraintClosed :: Fact -> Bool
constraintClosed (Fact t (Store.toBody -> cs)) =
  let bodyVars = foldr (S.union . freeVars) S.empty cs
  in  bodyVars `S.isSubsetOf` freeVars t
