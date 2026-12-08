{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE FlexibleInstances #-}
module Resolvable.Resolution
  ( FailureMap
  , putFailure
  , hasFailed
  , limitsSmallerEq
  , Failures
  , Solver
  , RSolver
  , Goal(..)
  , BoundedGoal
  , Limits
  , goal
  , Search(..)
  , sldAll
  , sldSome
  , sldFirst
  , clearFailures
  , runSLD ) where

import Control.Monad (when, guard)
import Control.Monad.Trans.Class (lift)
import qualified Control.Monad.Trans.State as St
import Data.Maybe (mapMaybe, maybeToList)
import Data.List (partition, intercalate, sortOn, uncons)
import qualified Data.Map as M

import qualified Resolvable.Constraint.Store as Store
import Resolvable.Prolog.Core
import Resolvable.Prolog.TermView
import Resolvable.Unification hiding (toList)
import qualified Resolvable.UnificationTree as UT
import Util.Fresh
import Util.Monad (concatMapM)

type Limits k = M.Map k Int

checkLimits :: Ord k => k -> Limits k -> Maybe (Limits k)
checkLimits ann ls = do
  guard $ maybe True (> 0) $ M.lookup ann ls
  return $ M.adjust (subtract 1) ann ls

limitsSmallerEq :: forall k. Ord k => Limits k -> Limits k -> Bool
limitsSmallerEq m1 = M.foldrWithKey aux True
  where
    aux :: k -> Int -> Bool -> Bool
    aux k v acc = acc && maybe False (<= v) (M.lookup k m1)

type FailureMap k = M.Map (SLDGoal ()) [Limits k]

goalKey :: BoundedGoal k -> SLDGoal ()
goalKey (canonicalGoal -> Goal _ ts st) = Goal () ts st

putFailure :: forall k. Ord k => BoundedGoal k -> FailureMap k -> FailureMap k
putFailure g@(Goal ls _ _) = M.alter aux (goalKey g)
  where
    insert :: [Limits k] -> [Limits k]
    insert lls = if any (limitsSmallerEq ls) lls
      then lls
      else ls : filter (\ls' -> not (limitsSmallerEq ls' ls)) lls

    aux :: Maybe [Limits k] -> Maybe [Limits k]
    aux = Just . maybe [ls] insert

hasFailed :: Ord k => BoundedGoal k -> FailureMap k -> Bool
hasFailed g@(Goal ls _ _) = maybe False (any (limitsSmallerEq ls)) . M.lookup (goalKey g)

type Failures k m = St.StateT (FailureMap k) m

type Solver m a = Store.SimplifyCache (FreshT m) a

type RSolver k m a = Solver (Failures k m) a

liftFailures :: Monad m => Failures k m a -> RSolver k m a
liftFailures = lift . lift

clearFailures :: Monad m => RSolver k m ()
clearFailures = liftFailures $ St.put M.empty

failed :: (Monad m, Ord k) => BoundedGoal k -> RSolver k m ()
failed = liftFailures . St.modify . putFailure

data Goal v a = Goal v a Store.ConstraintStore
  deriving (Eq, Ord)

type SLDGoal a = Goal a [STerm]

type BoundedGoal k = SLDGoal (Limits k)

finished :: Foldable f => Goal k (f a) -> Bool
finished (Goal _ gs _) = null gs

instance Apply a => Apply (Goal k a) where
  apply u (Goal limits ts st) = Goal limits (apply u ts) (apply u st)

instance Show (SLDGoal k) where
  show (Goal _ a st) = ":- " ++ intercalate ", " (map show $ a ++ Store.toBody st) ++ "."

instance (Ord k, TermStore a) => TermStore (Goal k a) where
  traverseTerms f (Goal limits ts st) = Goal limits <$> traverseTerms f ts <*> traverseTerms f st

instance Functor (Goal k) where
  fmap f (Goal limits as st) = Goal limits (f as) st

goal :: Limits k -> STerm -> (BoundedGoal k, Unifier)
goal limits g0 = (Goal limits [g0] Store.empty, termIdentity g0)

awayG :: Monad m => BoundedGoal k -> FreshT m (BoundedGoal k, Unifier)
awayG (Goal limits ts st) = runAwayT $ do
  ts' <- traverse awayT ts
  st' <- Store.awaySt st
  return $ Goal limits ts' st'

canonicalGoal :: BoundedGoal k -> BoundedGoal k
canonicalGoal g = fst $ runFresh $ awayG g

-- | Rules and their index in the program.
newtype RuleBase k = RuleBase (UT.Tree (Int, Rule k))

ruleBase :: [Rule k] -> RuleBase k
ruleBase = RuleBase . UT.fromList . zipWith (\i r -> (rhead r, (i, r))) [0..] . factsFirst

-- | Resolvents of a goal after simplifying their constraints. If the selected
-- atom has no resolvents, the goal is a dead end and recorded as failed.
resolution :: (Monad m, Ord a) => RuleBase a -> BoundedGoal a -> Unifier -> RSolver a m [(BoundedGoal a, Unifier)]
resolution _ g@(Goal _ [] _) u = return [(g, u)]
resolution rs g u = do
  gs <- concatMapM (uncurry simplify) (resolutionStep rs (UT.renameApart g))
  when (null gs) (failed g)
  return gs
  where
    simplify :: Monad m => BoundedGoal a -> Unifier -> RSolver a m [(BoundedGoal a, Unifier)]
    simplify (Goal ts limits st) u' = do
      st' <- Store.simplifyCached st
      return $ (, u ~> u') . Goal ts limits <$> st'

resolutionStep :: forall k. Ord k => RuleBase k -> BoundedGoal k -> [(BoundedGoal k, Unifier)]
resolutionStep _ g@(Goal _ [] _) = [(g, identity)]
resolutionStep rs@(RuleBase heads) (Goal limits (p:t) st) = case toView p of
  TVMin {} -> resolutionStep rs (Goal limits (member p (list minFacts) : t) st)
  TVMember x l -> do
    l' <- maybeToList $ collectList l
    u <- mapMaybe (unify x) l'
    return (apply u (Goal limits t st), u)
  _ -> mapMaybe (uncurry resolvent . fmap snd) $ sortOn (fst . snd) $ UT.match p heads identity
  where
    resolvent :: Unifier -> Rule k -> Maybe (BoundedGoal k, Unifier)
    resolvent u (Rule annotation _ b) = do
      let (stR, b') = Store.partitionConstraints b
      limits' <- checkLimits annotation limits
      return (apply u (Goal limits' (b' ++ t) (stR <> st)), u)

-- | Bool encodes whether the goal had no resolvents.
sld :: (Monad m, Ord k) => RuleBase k -> BoundedGoal k -> Unifier -> RSolver k m ([Unifier], [(BoundedGoal k, Unifier)], Bool)
sld _ (Goal _ [] _) u = return ([u], [], False)
sld rs g u = do
  (g', u') <- lift $ awayG g
  memoized <- liftFailures $ St.gets (hasFailed g)
  gs <- if memoized then return [] else resolution rs g' (u ~> u')
  let (done, rec) = partition (finished . fst) gs
  return (map snd done, rec, not memoized && null gs)

factsFirst :: [Rule k] -> [Rule k]
factsFirst = uncurry (++) . partition (null . snd . Store.partitionConstraints . rbody)

sldAll :: forall m k. (Monad m, Ord k) => [Rule k] -> BoundedGoal k -> Unifier -> RSolver k m [Unifier]
sldAll (ruleBase -> rs) = aux
  where
    aux :: BoundedGoal k -> Unifier -> RSolver k m [Unifier]
    aux g u = do
      (done, rec, _) <- sld rs g u
      recGs <- concatMapM (uncurry aux) rec
      when (null done && null recGs) (failed g)
      return $ done ++ recGs

-- | Outcome of a depth-first search for one solution.
data Search k
  = Solution Unifier
  | Aborted (BoundedGoal k)
  | Exhausted

sldFirst :: forall k m. (Monad m, Ord k) => (BoundedGoal k -> Bool) -> [Rule k] -> BoundedGoal k -> Unifier -> RSolver k m (Search k)
sldFirst stop (ruleBase -> rs) g0 u0 = aux [(g0, u0)]
  where
    aux :: [(BoundedGoal k, Unifier)] -> RSolver k m (Search k)
    aux [] = return Exhausted
    aux ((g, u) : gs) = do
      (done, rec, noResolvent) <- sld rs g u
      maybe (aux rec >>= \r -> case r of
                _ | noResolvent && stop g
                          -> return (Aborted g)
                Exhausted -> failed g >> aux gs
                _         -> return r)
            (return . Solution . fst)
            (uncons done)

sldSome :: (Monad m, Ord k) => [Rule k] -> BoundedGoal k -> Unifier -> RSolver k m (Maybe Unifier)
sldSome rs g u = do
  r <- sldFirst (const False) rs g u
  return $ case r of
    Solution u' -> Just u'
    _ -> Nothing

runSLD :: Monad m => RSolver k m a -> m (a, FailureMap k)
runSLD = (`St.runStateT` M.empty) . (`evalFreshT` 0) . Store.evalCached
