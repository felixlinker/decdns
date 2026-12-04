{-# LANGUAGE ScopedTypeVariables #-}
module Util.Fixpoint
  ( ChangedT
  , Changed
  , runChanged
  , onChange
  , changed
  , unchanged
  , fixpointM
  , fixpointSetM
  , fixpointSet ) where

import Control.Monad (foldM)
import qualified Control.Monad.Trans.State as St
import qualified Data.Set as S
import Data.Functor.Identity (Identity(runIdentity))

type ChangedT m = St.StateT Bool m
type Changed = St.State Bool

runChanged :: ChangedT m a -> m (a, Bool)
runChanged = (`St.runStateT` False)

onChange :: Monad m => (a -> b) -> (a -> b) -> ChangedT m a -> m b
onChange whenChanged whenUnchanged change = do
  (a, didChange) <- St.runStateT change False
  return $ (if didChange then whenChanged else whenUnchanged) a

changed :: Monad m => a -> ChangedT m a
changed a = St.put True >> return a

unchanged :: Monad m => a -> ChangedT m a
unchanged = return

fixpointM :: (Foldable t, Monad m) => (t a -> m (t a)) -> (a -> t a -> Changed (t a)) -> t a -> m (t a)
fixpointM step add = go
  where
    go acc = do
      output <- step acc
      let (acc', hasChanged) = runIdentity $ runChanged $ foldM (flip add) acc output
      if hasChanged then go acc' else return acc'

fixpointSetM :: forall m a. (Monad m, Ord a) => (S.Set a -> m (S.Set a)) -> S.Set a -> m (S.Set a)
fixpointSetM newF = fixpointM newF checkInsert
  where
    checkInsert :: a -> S.Set a -> Changed (S.Set a)
    checkInsert = S.alterF (\found -> St.modify (not found ||) >> return True)

fixpointSet :: Ord a => (S.Set a -> S.Set a) -> S.Set a -> S.Set a
fixpointSet f = runIdentity . fixpointSetM (return . f)
