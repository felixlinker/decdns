{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
module Resolvable.Consequences
  ( ResolutionOrder
  , resolutionOrder
  , Fact(..)
  , applySimplify
  , awayF
  , toRule
  , immediateConsequences
  , allResolvable ) where

import Data.Foldable (foldl')
import Data.Functor.Identity (Identity)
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
import qualified Util.Container as C
import qualified Util.CondensationGraph as CG
import Util.Fixpoint (fixpointM, changed, unchanged)
import Util.Fresh
import Util.Monad (concatMapM)

type CSolver a = Solver Identity a

-- TODO: This 'match' inspects body constraints and searcher for matching heads.
-- Might be worthwhile to peek into matched constraints as well, as those could
-- be contradictory.
-- | The annotations of all heads that unify with some @resolves@ atom of a
-- rule's body such that the rule's constraints remain satisfiable.
match :: UT.Tree Int -> Rule a -> S.Set Int
-- TODO: Maybe use foldr?
match heads (Rule _ h b)
  -- TODO: I believe first branch can be deleted; UT.match already checks functor
  | not (isResolves h) = S.empty
  | otherwise = foldl' add S.empty (concatMap (\p -> UT.match p heads identity) b')
  where
    st :: Store.ConstraintStore
    b' :: [STerm]
    (st, b') = filter isResolves <$> Store.partitionConstraints b

    add acc (u, i)
      | S.member i acc = acc
      | Store.solve (Store.simplify (apply u st)) == Just False = acc
      | otherwise = S.insert i acc

type TaggedRule = C.Tagged Int (Rule RComp)

taggedRule :: Rule RComp -> TaggedRule
taggedRule r = C.Tagged (rid $ rannotation r) r

type ResolutionOrder = G.Graph TaggedRule

-- | Rules need not be renamed apart: the heads in the tree only contain tree
-- variables.
resolutionOrder :: S.Set (Rule RComp) -> ResolutionOrder
resolutionOrder rs =
  let (facts, rs') = S.partition (not. any isResolves . rbody) rs
      gInit = foldr ((`G.insert` S.empty) . taggedRule) G.empty facts
  -- TODO: Could also your foldr here
  in  foldl' go gInit rs'
  where
    heads :: UT.Tree Int
    heads = UT.fromList
      $ map (\r -> (rhead r, rid $ rannotation r))
      $ filter (isResolves . rhead)
      $ S.toList rs

    byId :: M.Map Int TaggedRule
    byId = foldr (\r -> M.insert (rid $ rannotation r) (taggedRule r)) M.empty rs

    go :: ResolutionOrder -> Rule RComp -> ResolutionOrder
    go ord r = G.insert (taggedRule r) (S.map (byId M.!) (match heads r)) ord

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

-- TODO: Probably don't need; Facts already deduplicate so I might as well return the list immediately
factSet :: Facts -> S.Set Fact
factSet = S.fromList . map (canonFact . uncurry Fact) . UT.toList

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

immediateConsequences :: S.Set (Rule RComp) -> Fresh (S.Set Fact)
immediateConsequences (S.filter (isResolves . rhead) -> rs) = Store.evalCached $ do
  let ord = resolutionOrder rs
  let topo      = fromMaybe (error "condensation graph not acyclic") $ G.toTopoList $ CG.fromGraph ord
  let looping = S.filter (\i -> i `S.member` G.next ord i) (G.elems ord)
  m <- rec looping M.empty topo
  return $ factSet $ UT.unions $ M.elems m
  where
    rec :: S.Set TaggedRule -> Conseq -> [(S.Set TaggedRule, S.Set (S.Set TaggedRule))] -> CSolver Conseq
    rec _ acc [] = return acc
    rec looping acc ((trs, deps):rest) = do
      let cacheK    = C.keysSet trs
      let solveRs   = map C.value $ S.toList trs
      let inFacts   = UT.unions $ mapMaybe ((`M.lookup` acc) . C.keysSet) (S.toList deps)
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
