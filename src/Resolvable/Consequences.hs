{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
module Resolvable.Consequences
  ( ResolutionOrder
  , ruleDependencies
  , resolutionOrder
  , Fact(..)
  , applySimplify
  , awayF
  , toRule
  , immediateConsequences
  , allResolvable ) where

import Control.Monad (foldM)
import Data.Functor.Identity (Identity)
import qualified Data.IntMap as IM
import qualified Data.Set as S
import qualified Data.Map as M
import Data.Maybe (fromMaybe, mapMaybe)

import DNS.Name (Name)
import qualified DNS.RecordType as T
import qualified Resolvable.Constraint.Store as Store
import Resolvable.Prolog.Core
import Resolvable.Prolog.TermView
import Resolvable.Resolution
import Resolvable.Unification
import qualified Resolvable.UnificationTree as UT
import Resolvable.Resolvability (RComp(rid))
import qualified Util.Graph as G
import qualified Util.CondensationGraph as CG
import Util.Fixpoint (fixpointM, changed, unchanged)
import Util.Fresh
import Util.Monad (concatMapM)

type CSolver a = Solver Identity a

-- | Heads of rules annotated with the rule's ID and constraints.
type Heads = UT.Tree (Int, Store.ConstraintStore)

-- | The IDs of all heads that unify with some atom of a rule's body such that
-- the rule's constraints together with the matched head's constraints remain
-- satisfiable. Only @resolves@ heads are stored, so 'UT.match' only matches
-- @resolves@ atoms.
match :: Heads -> Rule a -> S.Set Int
match heads (Rule _ _ b) = foldr add S.empty (concatMap (\p -> UT.match p heads identity) b')
  where
    st :: Store.ConstraintStore
    b' :: [STerm]
    (st, b') = Store.partitionConstraints b

    add (u, (i, stHead)) acc
      | S.member i acc = acc
      | Store.solve (Store.simplify (apply u (st <> stHead))) == Just False = acc
      | otherwise = S.insert i acc

data ResolutionOrder = ResolutionOrder
  { ruleDependencies :: G.Graph Int
  , rulesById :: IM.IntMap (Rule RComp) }

instance Show ResolutionOrder where
  show (ResolutionOrder graph rules) = G.showWith (show . (rules IM.!)) graph

ruleId :: Rule RComp -> Int
ruleId = rid . rannotation

-- | Rules need not be renamed apart: the heads in the tree only contain tree
-- variables.
resolutionOrder :: S.Set (Rule RComp) -> ResolutionOrder
resolutionOrder rs =
  let (facts, rs') = S.partition (not. any isResolves . rbody) rs
      gInit = foldr ((`G.insert` S.empty) . ruleId) G.empty facts
      graph = foldr (\r -> G.insert (ruleId r) (match heads r)) gInit rs'
  in  ResolutionOrder graph byId
  where
    heads :: Heads
    heads = UT.fromList
      $ map (\r -> (rhead r, (ruleId r, fst $ Store.partitionConstraints $ rbody r)))
      $ filter (isResolves . rhead)
      $ S.toList rs

    byId :: IM.IntMap (Rule RComp)
    byId = foldr (\r -> IM.insert (ruleId r) r) IM.empty rs

data Fact = Fact STerm Store.ConstraintStore
  deriving (Eq, Ord)

awayF :: Monad m => Fact -> FreshT m Fact
awayF (Fact h st) = fmap fst $ runAwayT $ do
  h' <- awayT h
  st' <- Store.awaySt st
  return $ Fact h' st'

canonFact :: Fact -> Fact
canonFact = runFresh . awayF

type Facts = UT.Tree Store.ConstraintStore

-- | The facts of a tree. The tree already deduplicates facts up to variable
-- renaming, so the result contains no duplicates.
factList :: Facts -> [Fact]
factList = map (canonFact . uncurry Fact) . UT.toList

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

-- | A rule's head, constraint store, and remaining body.
type Pending = (STerm, Store.ConstraintStore, [STerm])

solveBody :: Facts -> Rule a -> CSolver Facts
solveBody fs (Rule _ h b) = do
  let (st, b') = Store.partitionConstraints b
  UT.fromList <$> solveGoal (h, st, b')
  where
    solveGoal :: Pending -> CSolver [(STerm, Store.ConstraintStore)]
    solveGoal (h', st, []) = map (h',) <$> Store.simplifyCached st
    solveGoal (h', st, p:ps) = do
      sts <- Store.simplifyCached st
      concatMapM solveAtom sts
      where
        solveAtom :: Store.ConstraintStore -> CSolver [(STerm, Store.ConstraintStore)]
        solveAtom st' = case toView p of
            TVResolves {} -> rec
              $ map (\(u, stNew) -> UT.renameApart $ apply u (h', st' <> stNew, ps))
              $ UT.match p fs identity
            TVMin {} -> solveGoal (h', st', member p (list minFacts) : ps)
            TVMember x l -> rec
              $ mapMaybe (fmap (`apply` (h', st', ps)) . unify x)
              $ fromMaybe [] (collectList l)
            _ -> error "unsupported atom encountered"
          where
            rec :: [Pending] -> CSolver [(STerm, Store.ConstraintStore)]
            rec = concatMapM solveGoal

solve :: Facts -> [Rule a] -> CSolver Facts
solve kb = fmap UT.unions . mapM (solveBody kb)

solveFixpoint :: Facts -> [Rule a] -> CSolver Facts
solveFixpoint kb rules = fixpointM step merge kb
  where
    step acc = solve acc rules
    merge new acc
      | new `UT.isSubsetOf` acc = unchanged acc
      | otherwise = changed (UT.union acc new)

type Conseq = M.Map (S.Set Int) Facts

immediateConsequences :: S.Set (Rule RComp) -> Fresh [Fact]
immediateConsequences (S.filter (isResolves . rhead) -> rs) = Store.evalCached $ do
  let topo = fromMaybe (error "condensation graph not acyclic") $ G.toTopoList $ CG.fromGraph ruleDeps
  m <- foldM solveComponent M.empty topo
  return $ factList $ UT.unions $ M.elems m
  where
    order :: ResolutionOrder
    order = resolutionOrder rs

    ruleDeps :: G.Graph Int
    ruleDeps = ruleDependencies order

    solveComponent :: Conseq -> (S.Set Int, S.Set (S.Set Int)) -> CSolver Conseq
    solveComponent acc (ids, deps) = do
      let solveRs = map (rulesById order IM.!) $ S.toList ids
      let inFacts = UT.unions $ mapMaybe (`M.lookup` acc) (S.toList deps)
      fs <- if S.size ids > 1 || any (\i -> i `S.member` G.next ruleDeps i) ids
          then solveFixpoint inFacts solveRs
          else solve inFacts solveRs
      return $ M.insert ids fs acc

allResolvable :: Name String -> [Fact] -> S.Set Fact
allResolvable (nameTerm -> startZone) = foldr aux S.empty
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
