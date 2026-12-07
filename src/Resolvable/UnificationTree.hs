{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-partial-fields #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}
module Resolvable.UnificationTree
  ( Tree
  , TermStore(..)
  , empty
  , singleton
  , fromList
  , union
  , unions
  , isSubsetOf
  , toList
  , match
  , renameApart ) where

import Data.Functor.Identity (Identity(..))
import Data.Bifunctor (first)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, maybeToList, mapMaybe)
import qualified Data.Set as S

import Resolvable.Prolog.Core
import Resolvable.Unification (Apply(..), TermStore(..), Unifier(..), Unify(..), AwayT, awayWithT, runAwayT)
import Util.Fresh (runFresh)

type TermIndex a = M.Map STerm (Node a)

-- | The children of a branch are keyed by the argument stored at that node.
-- Children with ground keys are kept apart so that they can be looked up.
data Node a
  = Leaf (S.Set a)
  | Branch
    { groundChildren :: TermIndex a
    , openChildren :: TermIndex a }
  deriving (Eq, Ord)

unifyingChildren :: Unifier -> STerm -> TermIndex a -> [(Unifier, Node a)]
unifyingChildren u t = mapMaybe (\(k, n) -> (,n) <$> extendUnifier t k u) . M.toList

-- | Invariant: all paths below a functor have as many arguments as its arity.
newtype Tree a = Tree (M.Map (String, Int) (Node a))
  deriving (Eq, Ord)

instance Show a => Show (Tree a) where
  show = show . toList

-- | The functor and arguments of a term. Only functor terms can be stored or
-- matched.
path :: STerm -> ((String, Int), [STerm])
path (TFunctor f as) = ((f, n), as)
  where n = length as
path t = error $ "unification tree: not a functor term: " ++ show t

unpath :: (String, Int) -> [STerm] -> STerm
unpath (f, _) = TFunctor f

treeVar :: Char
treeVar = '@'

treeVarPrefix :: String
treeVarPrefix = treeVar:""

empty :: Tree a
empty = Tree M.empty

-- | A tree holding a single annotated term in canonical form.
singleton :: forall a. TermStore a => STerm -> a -> Tree a
singleton t a = Tree $ M.singleton key (foldr node (Leaf $ S.singleton a') args')
  where
    key :: (String, Int)
    args :: [STerm]
    (key, args) = path t

    args' :: [STerm]
    a' :: a
    (args', a') = runFresh $ fst <$> runAwayT ((,) <$> traverse canon args <*> traverseTerms canon a)

    canon :: STerm -> AwayT Identity STerm
    canon = awayWithT treeVarPrefix

    node :: STerm -> Node a -> Node a
    node k n
      | ground k = Branch { groundChildren = M.singleton k n, openChildren = M.empty }
      | otherwise = Branch { groundChildren = M.empty, openChildren = M.singleton k n }

fromList :: TermStore a => [(STerm, a)] -> Tree a
fromList = unions . map (uncurry singleton)

union :: Ord a => Tree a -> Tree a -> Tree a
union (Tree t) (Tree t') = Tree $ M.unionWith unionN t t'
  where
    unionN :: Ord a => Node a -> Node a -> Node a
    unionN (Leaf s) (Leaf s') = Leaf (S.union s s')
    unionN c@(Branch {}) c'@(Branch {}) = Branch
      { groundChildren = M.unionWith unionN (groundChildren c) (groundChildren c')
      , openChildren = M.unionWith unionN (openChildren c) (openChildren c') }
    unionN _ _ = error "invariant error: paths of different lengths"

unions :: Ord a => [Tree a] -> Tree a
unions = foldr union empty

isSubsetOf :: Ord a => Tree a -> Tree a -> Bool
isSubsetOf (Tree t) (Tree t') = M.isSubmapOfBy subN t t'
  where
    subN :: Ord a => Node a -> Node a -> Bool
    subN (Leaf s) (Leaf s') = S.isSubsetOf s s'
    subN c@(Branch {}) c'@(Branch {}) =
      M.isSubmapOfBy subN (groundChildren c) (groundChildren c')
        && M.isSubmapOfBy subN (openChildren c) (openChildren c')
    subN _ _ = False

toList :: Tree a -> [(STerm, a)]
toList (Tree t) = concatMap (\(key, n) -> map (first (unpath key)) (paths n)) (M.toList t)
  where
    paths :: Node a -> [([STerm], a)]
    paths (Leaf s) = map ([],) (S.toList s)
    paths c = concatMap (\(k, n) -> map (first (k:)) (paths n)) (M.toList (groundChildren c) ++ M.toList (openChildren c))

-- TODO: Change order of arguments to Tree a -> STerm -> ...
-- | Unify a term with all terms of a tree, extending the given unifier.
-- Returns each resulting unifier together with the matched term's payload.
-- Stored terms are not renamed: the term and the unifier must not contain tree
-- variables (see 'isTreeVar') unless sharing them is intended.
match :: forall a. STerm -> Tree a -> Unifier -> [(Unifier, a)]
match t (Tree tree) u = maybe [] (go u args) (M.lookup key tree)
  where
    key :: (String, Int)
    args :: [STerm]
    (key, args) = path t

    go :: Unifier -> [STerm] -> Node a -> [(Unifier, a)]
    go u' [] (Leaf s) = map (u',) (S.toList s)
    go u' ((apply u' -> q') : qs) c =
      let viaGround = if ground q'
          -- A ground argument unifies with a ground key iff they are equal.
          then maybeToList (M.lookup q' (groundChildren c)) >>= go u' qs
          else rec (groundChildren c)
      in  viaGround ++ rec (openChildren c)
      where
        rec :: TermIndex a -> [(Unifier, a)]
        rec = concatMap (uncurry (`go` qs)) . unifyingChildren u' q'
    go _ _ _ = error "invariant error: paths of different lengths"

isTreeVar :: String -> Bool
isTreeVar (c:_) | c == treeVar = True
isTreeVar _ = False

-- | Ensures that input argument has no overlapping name with a
-- 'Tree'.
renameApart :: TermStore a => a -> a
renameApart = runIdentity . traverseTerms (\t -> Identity $ fromMaybe t $ mapFrees (fmap TVar . rename) t)
  where
    rename :: String -> Maybe String
    rename v
      | isTreeVar v = Just (treeVar:v)
      | otherwise = Nothing
