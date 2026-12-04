{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Resolvable.Consequences
  ( ResolutionOrder
  , resolutionOrder
  , Fact(..)
  , applySimplify
  , awayF
  , toRule
  , immediateConsequences
  , allResolvable ) where

import Control.Monad (foldM, guard)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (runExcept)
import Data.Either (fromRight)
import Data.Foldable (Foldable(foldl'))
import Data.Functor.Identity (Identity)
import qualified Data.Set as S
import qualified Data.Map as M
import Data.Maybe (listToMaybe, mapMaybe, isJust, fromMaybe)

import DNS.Name (Name)
import qualified DNS.RecordType as T
import qualified Resolvable.Constraint.Store as Store
import Resolvable.Prolog.Core
import Resolvable.Prolog.TermView
import Resolvable.Resolution
import Resolvable.Unification
import Resolvable.Resolvability (RComp(rid))
import qualified Util.Graph as G
import qualified Util.Container as C
import qualified Util.CondensationGraph as CG
import Util.Monad (exceptMaybe)
import Util.Fixpoint
import Util.Fresh

type CSolver a = Solver Identity a

awayR :: Monad m => Rule a -> FreshT m (Rule a)
awayR (Rule a h b) = fmap fst $ runAwayT $ do
  fr <- traverse awayT (h:b)
  case fr of
    (h':b') -> return $ Rule a h' b'
    _ -> undefined

-- | @match r@ is meant to be partially applied: the body of @r@ is partitioned
-- only once and then matched against many candidate rules.
match :: Rule a -> Rule a -> Bool
match (Rule _ hr b)
  | not (isResolves hr) = const False
  | otherwise = aux
  where
    st :: Store.ConstraintStore
    b' :: [STerm]
    (st, b') = filter isResolves <$> Store.partitionConstraints b

    aux :: Rule a -> Bool
    aux (Rule _ h _)
      | not (isResolves h) = False
      | otherwise = isJust $ do
        u <- listToMaybe $ mapMaybe (`unify` h) b'
        maybe (return ()) guard $ Store.solve $ Store.simplify $ apply u st

type TaggedRule = C.Tagged Int (Rule RComp)

taggedRule :: Rule RComp -> TaggedRule
taggedRule r = C.Tagged (rid $ rannotation r) r

type ResolutionOrder = G.Graph TaggedRule

resolutionOrder :: forall m. Monad m => S.Set (Rule RComp) -> FreshT m ResolutionOrder
resolutionOrder rs =
  let (facts, rs') = S.partition (not. any isResolves . rbody) rs
      gInit = foldr ((`G.insert` S.empty) . taggedRule) G.empty facts
  in  foldM go gInit rs'
  where
    go :: ResolutionOrder -> Rule RComp -> FreshT m ResolutionOrder
    go ord r = do
      matchR <- match <$> awayR r
      return $ G.insert (taggedRule r) (S.map taggedRule $ S.filter matchR rs) ord

data Fact = Fact STerm Store.ConstraintStore
  deriving (Eq, Ord)

awayF :: Monad m => Fact -> FreshT m Fact
awayF (Fact h st) = fmap fst $ runAwayT $ do
  h' <- awayT h
  st' <- Store.awaySt st
  return $ Fact h' st'

canonFact :: Fact -> Fact
canonFact = runFresh . awayF

factSet :: Foldable f => f Fact -> S.Set Fact
factSet = foldr (S.insert . canonFact) S.empty

instance Unify Fact where
  extendUnifier (Fact f _) (Fact f' _) = extendUnifier f f'

instance Apply Fact where
  apply u (Fact t st) = Fact (apply u t) (apply u st)

applySimplify :: Unifier -> Fact -> [Fact]
applySimplify u f =
  let Fact t st = apply u f
  in  Fact t <$> Store.simplify st

instance Show Fact where
  show = show . toRule

toRule :: Fact -> Rule ()
toRule (Fact f cs) = Rule () f (Store.toBody cs)

solveBody :: S.Set Fact -> Rule a -> CSolver (S.Set Fact)
solveBody fs r = do
  Rule _ h b <- lift $ awayR r
  let (st, b') = Store.partitionConstraints b
  let us = foldl' solvePredicate [(identity, st)] b'
  facts <- concat <$> mapM (uncurry $ toFact h) us
  return $ factSet facts
  where
    toFact :: STerm -> Unifier -> Store.ConstraintStore -> CSolver [Fact]
    toFact h u st = do
      reduced <- Store.simplifyCached (apply u st)
      return $ Fact (apply u h) <$> reduced

    solvePredicate :: [(Unifier, Store.ConstraintStore)] -> STerm -> [(Unifier, Store.ConstraintStore)]
    solvePredicate choices p = case toView p of
      TVResolves {} ->
        -- Prefilter for performance
        let candidates = filter (\(Fact h _) -> compatible p h) (S.toList fs)
        in concatMap
          (\(u, accSt) -> foldr
            (\(Fact h st) acc ->
              maybe acc (\u' -> (u', apply u' (accSt <> st)) : acc) (extendUnifier p h u))
            []
            candidates)
          choices
      TVMin {} -> solvePredicate choices (member p (list minFacts))
      TVMember x l -> concatMap
        (\(u, accSt) -> fromRight [] $ runExcept $ do
          l' <- exceptMaybe "member" (collectList $ apply u l)
          return $ mapMaybe (\el -> do
            u' <- extendUnifier x el u
            return (u', apply u' accSt))
            l')
        choices
      _ -> error "unsupported atom encountered"

solveFixpoint :: forall a t. Traversable t => S.Set Fact -> t (Rule a) -> CSolver (S.Set Fact)
solveFixpoint prog addFrom = fixpointSetM step prog
  where
    step :: S.Set Fact -> CSolver (S.Set Fact)
    step acc = do
      solved <- mapM (solveBody acc) addFrom
      return $ S.unions solved

solve :: forall a t. Traversable t => S.Set Fact -> t (Rule a) -> CSolver (S.Set Fact)
solve kb addFrom = do
  solved <- mapM (solveBody kb) addFrom
  return $ S.unions solved

type Conseq = M.Map (S.Set Int) (S.Set Fact)

immediateConsequences :: S.Set (Rule RComp) -> Fresh (S.Set Fact)
immediateConsequences (S.filter (isResolves . rhead) -> rs) = Store.evalCached $ do
  ord <- lift $ resolutionOrder rs
  let topo      = fromMaybe (error "condensation graph not acyclic") $ G.toTopoList $ CG.fromGraph ord
  let looping = S.filter (\i -> i `S.member` G.next ord i) (G.elems ord)
  m <- rec looping M.empty topo
  return $ S.unions $ M.elems m
  where
    rec :: S.Set TaggedRule -> Conseq -> [(S.Set TaggedRule, S.Set (S.Set TaggedRule))] -> CSolver Conseq
    rec _ acc [] = return acc
    rec looping acc ((trs, deps):rest) = do
      let cacheK    = C.keysSet trs
      let solveRs   = map C.value $ S.toList trs
      let inFacts   = foldr (maybe id (<>) . (`M.lookup` acc) . C.keysSet) S.empty deps
      fs <- if S.size cacheK > 1 || any (`S.member` looping) trs
          then solveFixpoint inFacts solveRs
          else solve inFacts solveRs
      rec looping (M.insert cacheK fs acc) rest

allResolvable :: Name String -> S.Set Fact -> S.Set Fact
allResolvable (nameTerm -> startZone) = foldr aux S.empty . S.toList
  where
    aux :: Fact -> S.Set Fact -> S.Set Fact
    aux f acc = maybe acc (`S.insert` acc) (resolvableFact startZone f)

-- TODO: Restrict neqs to variables that occur in new head term
resolvableFact :: STerm -> Fact -> Maybe Fact
resolvableFact startZone (Fact t neqs) = (`Fact` neqs) <$> resolvableFromResolves startZone t

resolvableFromResolves :: Eq a => Term a -> Term a -> Maybe (Term a)
resolvableFromResolves startZone (toView -> TVResolves r@(Resolves { resolvesZone = z, resolvesQType = qt, resolvesVerify = qv }))
  -- Do not report referral data as resolvable
  | z /= startZone = Nothing
  -- Do not report structural records as resolvable
  | qt `elem` map ttypeTerm [T.CNAME, T.DNAME, T.SOA, T.NS, T.DS, T.DNSKEY, T.NSEC, T.NSEC3, T.NSEC3PARAM, T.RRSIG] = Nothing
  | otherwise =
    let resolvableVal = case toView qv of
          TVNoVal -> bot
          TVVal _ -> top
          _ -> error "invariant error"
    in Just $ resolvable
      (resolvesQType r)
      (resolvesQName r)
      resolvableVal
resolvableFromResolves _ _ = Nothing
