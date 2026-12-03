{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Util.CondensationGraph
  ( CondensationGraph
  , fromGraph ) where

import qualified Data.Map.Strict as M
import qualified Data.Set as S

import qualified Util.Graph as G

type CondensationGraph a = G.Graph (S.Set a)

fromGraph :: forall a. Ord a => G.Graph a -> CondensationGraph a
fromGraph g = G.irreflexive $ G.map (componentOf M.!) g
  where
    toMap :: Ord b => S.Set b -> M.Map b (S.Set b)
    toMap s = M.fromList $ map (, s) (S.toList s)

    componentOf :: M.Map a (S.Set a)
    componentOf = foldr ((<>) . toMap) M.empty (G.tarjan g)
