{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ViewPatterns #-}
module Resolvable.Unification
  ( Unifier(..)
  , (~>)
  , Unify(..)
  , Apply(..)
  , TermStore(..)
  , identity
  , isIdentity
  , termIdentity
  , toList
  , domain
  , restrict
  , partitionValuation
  , isRenaming
  , nonTrivial
  , filterRenamings
  , unify
  , unifies
  , compatible
  , AwayT
  , runAwayT
  , awayT
  , awayWithT
  , away ) where

import Control.Monad (guard)
import Control.Monad.Trans.Class (lift)
import qualified Control.Monad.Trans.State.Strict as St
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Bifunctor (Bifunctor(bimap))
import Data.List (intercalate)
import Data.Maybe (fromMaybe, isJust, isNothing)

import Resolvable.Prolog.Core
import Util.Fresh

newtype Unifier = Unifier (M.Map STerm STerm)
  deriving Eq

(~>) :: Unifier -> Unifier -> Unifier
Unifier m1 ~> u = Unifier $ M.map (apply u) m1

instance Show Unifier where
  show (Unifier m) = "{" ++ intercalate ", " (map (\(k, v) -> show k ++ " -> " ++ show v) (M.toList m)) ++ "}"

class Apply t where
  apply :: Unifier -> t -> t

instance Apply t => Apply [t] where
  apply u = map (apply u)

instance (Apply a, Apply b) => Apply (a, b) where
  apply u = bimap (apply u) (apply u)

instance (Apply a, Apply b, Apply c) => Apply (a, b, c) where
  apply u (a, b, c) = (apply u a, apply u b, apply u c)

instance Apply (Rule a) where
  apply u (Rule ann h b) = Rule ann (apply u h) (apply u b)

instance (Apply a, Ord a) => Apply (S.Set a) where
  apply u = S.map (apply u)

-- | Values that store terms, e.g., payloads whose terms may share variables
-- with an annotated term.
class Ord a => TermStore a where
  traverseTerms :: Applicative f => (STerm -> f STerm) -> a -> f a

-- | Stores without terms, e.g., identifiers.
instance TermStore () where
  traverseTerms _ = pure

instance TermStore Int where
  traverseTerms _ = pure

instance TermStore STerm where
  traverseTerms f = f

instance TermStore (Rule a) where
  traverseTerms f (Rule ann h b) = Rule ann <$> f h <*> traverse f b

instance TermStore a => TermStore [a] where
  traverseTerms f = traverse (traverseTerms f)

instance (TermStore a, TermStore b) => TermStore (a, b) where
  traverseTerms f (a, b) = (,) <$> traverseTerms f a <*> traverseTerms f b

instance (TermStore a, TermStore b, TermStore c) => TermStore (a, b, c) where
  traverseTerms f (a, b, c) = (,,) <$> traverseTerms f a <*> traverseTerms f b <*> traverseTerms f c

identity :: Unifier
identity = Unifier M.empty

isIdentity :: Unifier -> Bool
isIdentity (Unifier m) = M.foldrWithKey (\a b -> (&&) (a == b)) True m

termIdentity :: STerm -> Unifier
termIdentity t =
  let vs = S.toList $ vars t
  in Unifier $ M.fromList $ zip vs vs

singleton :: STerm -> STerm -> Unifier
singleton v@(TVar _) t = Unifier (M.singleton v t)
singleton _ _ = undefined

toList :: Unifier -> [(STerm, STerm)]
toList (Unifier u) = M.toList u

domain :: Unifier -> S.Set STerm
domain (Unifier m) = M.keysSet m

restrict :: S.Set STerm -> Unifier -> Unifier
restrict dom (Unifier m) = Unifier $ M.filterWithKey (\k _ -> S.member k dom) m

partitionValuation :: Unifier -> (Unifier, Unifier)
partitionValuation (Unifier m) = bimap Unifier Unifier $ M.partition ground m

isRenaming :: Unifier -> Bool
isRenaming (Unifier (M.elems -> ts)) = all isVar ts && not (hasDuplicates ts)
  where
    hasDuplicates :: Ord a => [a] -> Bool
    hasDuplicates = isNothing . foldr (\a -> (>>= S.alterF insertP a)) (Just S.empty)

    insertP :: Bool -> Maybe Bool
    insertP False = Just True  -- Insert if not found
    insertP True = Nothing     -- Abort if found

nonTrivial :: Unifier -> Bool
nonTrivial (Unifier m) = not $ all isVar m

-- Remove all renamings from the unifier.
-- For example, [X -> Z, Y -> Z] becomes [Y -> X].
filterRenamings :: Unifier -> Unifier
filterRenamings (Unifier m) = fst $ foldr foldf (identity, identity) $ M.toList m
  where
    foldf :: (STerm, STerm) -> (Unifier, Unifier) -> (Unifier, Unifier)
    foldf (from, to) (acc@(Unifier m'), aux@(Unifier m''))
      -- Apply the unifier to @to@ as it either does or may contain the dropped
      -- renaming. Need not apply unifier to @from@ because we always store
      -- unifier in a form where there are no chains of renamings.
      | to `M.member` m'' || not (isVar to) = (Unifier (M.insert from (apply aux to) m'), aux)
      -- Drop the mapping from @from@ to @to@ and stores its inverse in the
      -- auxiliary unifier.
      | otherwise = (acc, Unifier (M.insert to from m''))

instance Apply STerm where
  apply u t = fromMaybe t (applyLazy u t)

-- | Applies a unifier and returns 'Nothing' if the term is unchanged. Thereby,
-- unchanged subterms are shared and not copied.
applyLazy :: Unifier -> STerm -> Maybe STerm
applyLazy (Unifier m)
  | M.null m = const Nothing
  | otherwise = mapFrees (\v -> M.lookup (TVar v) m)

unify :: Unify a => a -> a -> Maybe Unifier
unify t1 t2 = extendUnifier t1 t2 identity

unifies :: Unify a => a -> a -> Bool
unifies t1 t2 = isJust (unify t1 t2)

-- | Checks whether two terms may unify.
compatible :: STerm -> STerm -> Bool
compatible t t' = shallow t t' && case (t, t') of
  (TFunctor _ as, TFunctor _ bs) -> and (zipWith shallow as bs) && and (zipWith compatible as bs)
  _ -> True
  where
    shallow :: STerm -> STerm -> Bool
    shallow (TVar _) _ = True
    shallow _ (TVar _) = True
    shallow (TForAll _ _) _ = True
    shallow _ (TForAll _ _) = True
    shallow (TFunctor f as) (TFunctor g bs) = f == g && length as == length bs
    shallow a b = a == b

class Unify a where
  extendUnifier :: a -> a -> Unifier -> Maybe Unifier

instance Unify STerm where
  -- The unifier is kept normal: no variable of its domain occurs in its range.
  -- Hence, bound variables are dereferenced once when encountered and @u@ is
  -- only applied to terms that are bound to a variable.
  extendUnifier from to u@(Unifier m) = unif from to
    where
      unifList :: [STerm] -> [STerm] -> Maybe Unifier
      unifList (a:as) (b:bs) = extendUnifier a b =<< unifList as bs
      unifList [] [] = Just u
      unifList _ _ = Nothing

      -- @v@ is not in the domain of @u@: the guards in 'unif' dereference
      -- bound variables before calling this function.
      unifVar :: STerm -> STerm -> Maybe Unifier
      unifVar v (apply u -> t)
        | t == v = Just u
        | subterm v t = Nothing
        | otherwise = Just $ Unifier $ M.insert v t $ M.map (apply (singleton v t)) m

      unif :: STerm -> STerm -> Maybe Unifier
      unif v@(TVar _) t
        | Just v' <- M.lookup v m = extendUnifier v' t u
        | otherwise = unifVar v t
      unif t v@(TVar _)
        | Just v' <- M.lookup v m = extendUnifier t v' u
        | otherwise = unifVar v t
      unif (TFunctor op1 args1) (TFunctor op2 args2)
        | op1 == op2 = unifList args1 args2
        | otherwise  = Nothing
      unif (TFunctor _ _) _ = Nothing
      unif (TForAll vs a) (TForAll ws b)
        | vs == ws = do
          u'@(Unifier m') <- extendUnifier a b u
          guard (all ((`M.notMember` m') . TVar) vs)
          return u'
        | otherwise = Nothing
      unif (TForAll _ _) _ = Nothing
      unif TEmptyList TEmptyList = Just u
      unif TEmptyList _ = Nothing
      unif (TAtom a) (TAtom b)
        | a == b    = Just u
        | otherwise = Nothing
      unif (TAtom _) _ = Nothing
      unif (TString a) (TString b)
        | a == b    = Just u
        | otherwise = Nothing
      unif (TString _) _ = Nothing
      unif (TInt a) (TInt b)
        | a == b = Just u
        | otherwise = Nothing
      unif (TInt _) _ = Nothing
      unif (TComplex d1) (TComplex d2)
        | d1 == d2 = Just u
        | otherwise = Nothing
      unif (TComplex _) _ = Nothing

type AwayT m a = St.StateT (M.Map String String) (FreshT m) a

runAwayT :: Monad m => AwayT m a -> FreshT m (a, Unifier)
runAwayT awayM = do
  (a, m) <- St.runStateT awayM M.empty
  return (a, Unifier $ M.fromList $ map (bimap TVar TVar) $ M.toList m)

awayT :: Monad m => STerm -> AwayT m STerm
awayT = awayWithT "V"

-- | Like 'awayT' but fresh variable names start with the given prefix.
awayWithT :: Monad m => String -> STerm -> AwayT m STerm
awayWithT prefix = go
  where
    go t | ground t = return t
    go (TVar varName) = do
      mapped <- St.gets (M.lookup varName)
      TVar <$> maybe (freshName prefix varName) return mapped
    go (TFunctor fn ts) = TFunctor fn <$> traverse go ts
    go (TForAll quantified term) = do
      quantified' <- traverse (freshName prefix) quantified
      TForAll quantified' <$> go term
    go term = return term

freshName :: Monad m => String -> String -> AwayT m String
freshName prefix varName = do
  n <- lift $ fresh prefix
  St.modify (M.insert varName n)
  return n

away :: Monad m => STerm -> FreshT m (STerm, Unifier)
away = runAwayT . awayT
