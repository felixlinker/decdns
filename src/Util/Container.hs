{-# LANGUAGE ViewPatterns #-}
module Util.Container
  ( Tagged(..)
  , keysSet
  , values ) where

import qualified Data.Set as S

data Tagged a b = Tagged
  { key :: a
  , value :: b }

instance Show b => Show (Tagged a b) where
  show (Tagged _ b) = show b

instance Functor (Tagged a) where
  fmap f (Tagged a b) = Tagged a $ f b

keysSet :: S.Set (Tagged a b) -> S.Set a
keysSet = S.mapMonotonic key

values :: Functor f => f (Tagged a b) -> f b
values = fmap value

instance Eq a => Eq (Tagged a b) where
  (key -> a) == (key -> a') = a == a'

instance Ord a => Ord (Tagged a b) where
  compare (key -> a) (key -> a') = compare a a'
