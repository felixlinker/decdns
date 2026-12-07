{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE InstanceSigs #-}
module Resolvable.Prolog.Core
  ( Term(..)
  , STerm
  , mapVarsF
  , mapFrees
  , freshVar
  , wildcard
  , wildcards3
  , wildcards4
  , wildcards6
  , freshVars2
  , freshVars3
  , freshVars4
  , freshVars5
  , freshVars6
  , freshVars7
  , freshVars8
  , freshVars9
  , replace
  , emptyList
  , tList
  , list
  , listWithTail
  , collectList
  , collectListWithTail
  , assoc
  , member
  , walk
  , isVar
  , ground
  , varNames
  , vars
  , freeVars
  , renameFunctor
  , subterm
  , Rule(..)
  , showWithAnnot
  , fact
  , isFact
  , mapRule
  , replaceSingletons
  , (Resolvable.Prolog.Core.^)

  , (\=)
  , lor
  , nott
  , (\+)
  , showKnowledgeBase

  , ttypeSym
  , dnskeyType
  , dsType
  , nsecType
  , closestEncloser
  , nsec3Type
  , rrsigType
  , aType
  , aaaaType
  , cnameType
  , dnameType
  , nsType
  , dnskey
  , ds
  , dnsWildcard
  , ttypeTerm
  , typeTerm
  , b64Term
  , algTerm
  , rrsetTerm
  , dataTerm
  , resolves
  , isResolves
  , resolvable
  , referralZone
  , top
  , bot
  , noVal
  , val
  , ad
  , minTerm
  , minFacts
  , isName
  , rrsigValid
  , digestValid
  , nsecUnsigned
  , nsec3Unsigned
  , keyTag
  , nameWithSynthesis
  , nameWithoutSynthesis
  , nameTerm
  , minNameLength
  , validLength ) where

import DNS.Name
import DNS.Record
import DNS.SEC.Crypto ( algorithmToInt, digestToInt, AlgorithmType, DigestType, nsec3DigestToInt, nsec3FlagsToInt )
import DNS.SEC.Keys (dnsKeyFlagsToInt)
import qualified DNS.RecordType as T
import NameConstraint
import Resolvable.Prolog.Symbols
import Util.Fresh (Fresh, fresh)
import Util.Bytes (toB64, toHex)
import Util.List (mapChanged)

import qualified Data.ByteString as BS
import Data.List (intercalate, groupBy, sortOn, isPrefixOf)
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.List.NonEmpty as NE
import Data.Char (toLower, toUpper)
import Data.Semigroup (Semigroup(..), sconcat)
import Data.Tuple (swap)
import Data.Maybe (isNothing, fromMaybe)

infixFunctors :: [String]
infixFunctors =
  [ caretSym
  , lorSym
  , negSym ]

-- | A Prolog term whose variable names, including quantifier binders, have type @a@.
data Term a = TFunctor String [Term a]
            | TForAll [a] (Term a)
            | TEmptyList
            | TVar a
            | TAtom String
            | TString String
            | TInt Int
            | TComplex Type
  deriving (Eq, Ord)

type STerm = Term String

mapVarsF :: Applicative f => (a -> f b) -> Term a -> f (Term b)
mapVarsF f (TFunctor n args) = TFunctor n <$> traverse (mapVarsF f) args
mapVarsF f (TForAll vs t) = TForAll <$> traverse f vs <*> mapVarsF f t
mapVarsF _ TEmptyList = pure TEmptyList
mapVarsF f (TVar n) = TVar <$> f n
mapVarsF _ (TAtom x) = pure (TAtom x)
mapVarsF _ (TString x) = pure (TString x)
mapVarsF _ (TInt x) = pure (TInt x)
mapVarsF _ (TComplex x) = pure (TComplex x)

-- | Substitutes free variables with terms. If auxiliary function returns
-- 'Nothing', term remains unchanged. This allows for sharing unchanged subterms
-- and avoids copying.
mapFrees :: Eq a => (a -> Maybe (Term a)) -> Term a -> Maybe (Term a)
mapFrees f (TFunctor n args) = TFunctor n <$> mapChanged (mapFrees f) args
mapFrees f (TForAll vs t) = TForAll vs <$> mapFrees (\v -> if v `elem` vs then Nothing else f v) t
mapFrees f (TVar n) = f n
mapFrees _ _ = Nothing

freshVar :: String -> Fresh STerm
freshVar = fmap TVar . fresh

wildcard :: Fresh STerm
wildcard = freshVar wildcardSym

wildcards3 :: Fresh (STerm, STerm, STerm)
wildcards3 = do
  wc1 <- wildcard
  wc2 <- wildcard
  wc3 <- wildcard
  return (wc1, wc2, wc3)

wildcards4 :: Fresh (STerm, STerm, STerm, STerm)
wildcards4 = do
  wc1 <- wildcard
  wc2 <- wildcard
  wc3 <- wildcard
  wc4 <- wildcard
  return (wc1, wc2, wc3, wc4)

wildcards6 :: Fresh (STerm, STerm, STerm, STerm, STerm, STerm)
wildcards6 = do
  wc1 <- wildcard
  wc2 <- wildcard
  wc3 <- wildcard
  wc4 <- wildcard
  wc5 <- wildcard
  wc6 <- wildcard
  return (wc1, wc2, wc3, wc4, wc5, wc6)

freshVars2 :: (String, String) -> Fresh (STerm, STerm)
freshVars2 (a, b) = do
  va <- freshVar a
  vb <- freshVar b
  return (va, vb)

freshVars3 :: (String, String, String) -> Fresh (STerm, STerm, STerm)
freshVars3 (a, b, c) = do
  va <- freshVar a
  vb <- freshVar b
  vc <- freshVar c
  return (va, vb, vc)

freshVars4 :: (String, String, String, String) -> Fresh (STerm, STerm, STerm, STerm)
freshVars4 (a, b, c, d) = do
  va <- freshVar a
  vb <- freshVar b
  vc <- freshVar c
  vd <- freshVar d
  return (va, vb, vc, vd)

freshVars5 :: (String, String, String, String, String)
           -> Fresh (STerm, STerm, STerm, STerm, STerm)
freshVars5 (a, b, c, d, e) = do
  va <- freshVar a
  vb <- freshVar b
  vc <- freshVar c
  vd <- freshVar d
  ve <- freshVar e
  return (va, vb, vc, vd, ve)

freshVars6 :: (String, String, String, String, String, String)
           -> Fresh (STerm, STerm, STerm, STerm, STerm, STerm)
freshVars6 (a, b, c, d, e, f) = do
  va <- freshVar a
  vb <- freshVar b
  vc <- freshVar c
  vd <- freshVar d
  ve <- freshVar e
  vf <- freshVar f
  return (va, vb, vc, vd, ve, vf)

freshVars7 :: (String, String, String, String, String, String, String)
           -> Fresh (STerm, STerm, STerm, STerm, STerm, STerm, STerm)
freshVars7 (a, b, c, d, e, f, g) = do
  va <- freshVar a
  vb <- freshVar b
  vc <- freshVar c
  vd <- freshVar d
  ve <- freshVar e
  vf <- freshVar f
  vg <- freshVar g
  return (va, vb, vc, vd, ve, vf, vg)

freshVars8 :: (String, String, String, String, String, String, String, String)
           -> Fresh (STerm, STerm, STerm, STerm, STerm, STerm, STerm, STerm)
freshVars8 (a, b, c, d, e, f, g, h) = do
  va <- freshVar a
  vb <- freshVar b
  vc <- freshVar c
  vd <- freshVar d
  ve <- freshVar e
  vf <- freshVar f
  vg <- freshVar g
  vh <- freshVar h
  return (va, vb, vc, vd, ve, vf, vg, vh)

freshVars9 :: (String, String, String, String, String, String, String, String, String)
           -> Fresh (STerm, STerm, STerm, STerm, STerm, STerm, STerm, STerm, STerm)
freshVars9 (a, b, c, d, e, f, g, h, i) = do
  va <- freshVar a
  vb <- freshVar b
  vc <- freshVar c
  vd <- freshVar d
  ve <- freshVar e
  vf <- freshVar f
  vg <- freshVar g
  vh <- freshVar h
  vi <- freshVar i
  return (va, vb, vc, vd, ve, vf, vg, vh, vi)

tBin :: String -> Term a -> Term a -> Term a
tBin n a b = TFunctor n [ a, b ]

tList :: Term a -> Term a -> Term a
tList = tBin listSym

emptyList :: Term a
emptyList = TEmptyList

list :: Foldable t => t (Term a) -> Term a
list ts = listWithTail ts TEmptyList

collectListWithTail :: Term a -> ([Term a], Maybe (Term a))
collectListWithTail = swap . rec
  where
    rec :: Term a -> (Maybe (Term a), [Term a])
    rec (TFunctor sym [a, b])
      | sym == listSym = (a:) <$> rec b
    rec TEmptyList = (Nothing, [])
    rec t = (Just t, [])

collectList :: Term a -> Maybe [Term a]
collectList t =
  let (l, mt) = collectListWithTail t
  -- Enforce that tail is empty
  in if isNothing mt then Just l else Nothing

listWithTail :: Foldable t => t (Term a) -> Term a -> Term a
listWithTail xs t = foldr (\x acc -> TFunctor listSym [ x, acc ]) t xs

assoc :: (Term a -> Term a -> Term a) -> NE.NonEmpty (Term a) -> Term a
assoc constructor (h NE.:| t) = foldr constructor h t

member :: Term a -> Term a -> Term a
member a b = TFunctor memberSym [ a, b ]

instance Show STerm where
  show t@(TFunctor op args)
    | op `elem` infixFunctors =
      case args of
        [ a ] -> op ++ " " ++ show a
        [ a, b ] -> show a ++ " " ++ op ++ " " ++ show b
        _ -> undefined
    | op == listSym =
      let (l, tl) = collectListWithTail t
      in "[" ++ intercalate ", " (map show l) ++ maybe "" (\x -> " | " ++ show x) tl ++ "]"
    | otherwise = op ++ "(" ++ intercalate ", " (map show args) ++ ")"
  show (TForAll vs t) = unwords $ "( forall" : map (show . TVar) vs ++ ["::", show t, ")"]
  show TEmptyList = "[]"
  show (TVar "") = undefined
  show v@(TVar (h:t))
    | isWildcard v = "_"
    | otherwise = toUpper h : t
  show (TAtom "") = undefined
  show (TAtom a) = '\'' : escape a ++ "'"
    where
      escape :: String -> String
      escape = concatMap (\c -> if c == '\'' then "\\'" else return c)
  show (TString s) = show s
  show (TInt i) = show i
  -- "Flatten" data for compilation to Prolog. We only maintain TComplex for
  -- reasoning purposes.
  show (TComplex dat) = show (dataTerm dat :: STerm)

walk :: Semigroup b => (Term a -> b) -> Term a -> b
walk f t@(TFunctor _ args) = sconcat (f t NE.:| map (walk f) args)
walk f t@(TForAll _ body) = f t <> walk f body
walk f TEmptyList = f TEmptyList
walk f t@(TVar _) = f t
walk f t@(TAtom _) = f t
walk f t@(TString _) = f t
walk f t@(TInt _) = f t
walk f t@(TComplex _) = f t

isVar :: Term a -> Bool
isVar (TVar {}) = True
isVar _ = False

wildcardSym :: String
wildcardSym = "wildcard"

isWildcard :: STerm -> Bool
isWildcard (TVar n) = wildcardSym `isPrefixOf` n
isWildcard _ = False

ground :: Term a -> Bool
ground (TVar _) = False
ground (TFunctor _ ts) = all ground ts
ground (TForAll _ body) = ground body
ground _ = True

varNames :: Term a -> [a]
varNames = walk grabVar
  where
    grabVar :: Term a -> [a]
    grabVar (TVar n) = [n]
    grabVar (TForAll ns _) = ns
    grabVar _ = []

vars :: Ord a => Term a -> S.Set (Term a)
vars = S.fromList . map TVar . varNames

freeVars :: Ord a => Term a -> S.Set (Term a)
freeVars v@(TVar _) = S.singleton v
freeVars (TFunctor _ ts) = S.unions $ map freeVars ts
freeVars (TForAll quant t) = foldr (S.delete . TVar) (freeVars t) quant
freeVars _ = S.empty

replace :: (Term a -> Term a) -> Term a -> Term a
replace f t = rec (f t)
  where
    rec (TFunctor op ts) = TFunctor op (map (replace f) ts)
    -- TODO: Can yield wrong result if replace changes quantified variables
    rec (TForAll vs body) = TForAll vs (replace f body)
    rec u@TEmptyList = u
    rec u@(TVar _) = u
    rec u@(TAtom _) = u
    rec u@(TString _) = u
    rec u@(TInt _) = u
    rec u@(TComplex _) = u

renameFunctor :: String -> String -> Term a -> Term a
renameFunctor from to = replace go
  where
    go :: Term a -> Term a
    go t@(TFunctor n args)
      | n == from = TFunctor to args
      | otherwise = t
    go t = t

subterm :: forall a. Eq a => Term a -> Term a -> Bool
subterm t1 = go
  where
    go :: Term a -> Bool
    go t | t == t1 = True
    go (TFunctor _ ts) = any go ts
    go (TForAll _ body) = go body
    go _ = False

(^) :: Term a -> Term a -> Term a
(^) = tBin caretSym

(\=) :: Term a -> Term a -> Term a
(\=) = tBin neqSym

lor :: Term a -> Term a -> Term a
lor = tBin lorSym

nott :: Term a -> Term a
nott = TFunctor notSym . (:[])

(\+) :: Term a -> Term a
(\+) t1 = TFunctor negSym [t1]

data Rule a = Rule
  { rannotation :: a
  , rhead :: STerm
  , rbody :: [STerm] }

instance Eq (Rule a) where
  Rule _ h1 b1 == Rule _ h2 b2 = h1 == h2 && b1 == b2

instance Ord (Rule a) where
  compare (Rule _ h1 b1) (Rule _ h2 b2) = compare (h1, b1) (h2, b2)

instance Functor Rule where
  fmap f (Rule a h b) = Rule (f a) h b

instance forall a. Show (Rule a) where
  show :: Rule a -> String
  -- NOTE: Below, we replace all variables that occur only once with wildcard
  -- variables. All these variables have technically the same variable name,
  -- i.e., that compilation is unsound w.r.t. rule equivalance. But as the
  -- compilation is only used to for showing, it is fine here.
  show r = case replaceSingletons r (TVar wildcardSym) of
    Rule _ h [] -> show h ++ "."
    Rule _ h b -> show h ++ " :- " ++ intercalate ", " (map show b) ++ "."

showWithAnnot :: Show a => Rule a -> String
showWithAnnot r = unwords [show r, "%", show (rannotation r)]

fact :: a -> STerm -> Rule a
fact ann h = Rule ann h []

isFact :: Rule a -> Bool
isFact = null . rbody

mapRule :: (STerm -> STerm) -> Rule a -> Rule a
mapRule f (Rule a h b) = Rule a (f h) (map f b)

varCount :: Rule a -> String -> Int
varCount (Rule _ (varNames -> hvs) (concatMap varNames -> bvs)) =
  let vs = foldr (M.alter (Just . maybe 1 (+1))) M.empty (hvs ++ bvs)
  in fromMaybe 0 . (`M.lookup` vs)

replaceSingletons :: Rule a -> STerm -> Rule a
replaceSingletons r with = mapRule (replace repF) r
  where
    vc :: String -> Int
    vc = varCount r

    repF :: STerm -> STerm
    repF v@(TVar n) = if vc n == 1 then with else v
    repF t = t

showKnowledgeBase :: Show a => [Rule a] -> String
showKnowledgeBase kb =
  let grouped = groupBy (\r1 r2 -> headName r1 == headName r2) kb
      -- Note that we use negation because facts will have @not . null . rbody@
      -- be @False@, which is ordered before @True@.
      factsFirst = map (sortOn (length . rbody)) grouped
  in unlines $ map showWithAnnot $ concat factsFirst
  where
    headName :: Rule a -> String
    headName (Rule _ (TFunctor n _) _) = n
    headName _ = undefined

ttypeSym :: T.Type -> String
ttypeSym = map toLower . show

dnskeyType :: Term a
dnskeyType = ttypeTerm T.DNSKEY

dsType :: Term a
dsType = ttypeTerm T.DS

nsecType :: Term a
nsecType = ttypeTerm T.NSEC

nsec3Type :: Term a
nsec3Type = ttypeTerm T.NSEC3

rrsigType :: Term a
rrsigType = ttypeTerm T.RRSIG

aType :: Term a
aType = ttypeTerm T.A

aaaaType :: Term a
aaaaType = ttypeTerm T.AAAA

cnameType :: Term a
cnameType = ttypeTerm T.CNAME

dnameType :: Term a
dnameType = ttypeTerm T.DNAME

nsType :: Term a
nsType = ttypeTerm T.NS

dnskey :: Term a -> Term a -> Term a -> Term a
dnskey a b c = TFunctor (ttypeSym T.DNSKEY) [a, b, c]

ds :: Term a -> Term a -> Term a -> Term a -> Term a
ds a b c d = TFunctor (ttypeSym T.DS) [a, b, c, d]

dnsWildcard :: Term a
dnsWildcard = TAtom "*"

ttypeTerm :: T.Type -> Term a
ttypeTerm = TAtom . map toLower . show

typeTerm :: Type -> Term a
typeTerm = ttypeTerm . toType

algTerm :: AlgorithmType -> Term a
algTerm = TInt . algorithmToInt

b64Term :: BS.ByteString -> Term a
b64Term = TString . toB64

hexTerm :: BS.ByteString -> Term a
hexTerm = TString . toHex

digestTerm :: DigestType -> Term a
digestTerm = TInt . digestToInt

rrsetTerm :: (Foldable f, Functor f) => f RData -> Term a
rrsetTerm = list . fmap (TComplex . rtype)

dataTerm :: Type -> Term a
dataTerm t = TFunctor (ttypeSym $ toType t) $ case t of
  A s -> [TString $ show s]
  AAAA s -> [TString $ show s]
  CNAME n -> [nameTerm n]
  DNAME n -> [nameTerm n]
  NS n -> [nameTerm n]
  TXT s -> [TString s]
  MX p n -> [TInt p, nameTerm n]
  SOA mn rn s rf rt e m -> [nameTerm mn, nameTerm rn, TInt s, TInt rf, TInt rt, TInt e, TInt m]
  DNSKEY (DNSKEYData fs alg k) -> [TInt (dnsKeyFlagsToInt fs), algTerm alg, b64Term k]
  RRSIG (RRSIGData ty alg ls ottl sigExp sigInc tag sigName sig) -> [ttypeTerm ty, algTerm alg, TInt ls, TInt ottl, TInt sigExp, TInt sigInc, TInt tag, nameTerm sigName, b64Term sig]
  NSEC (NSECData nextN covered) -> [nameTerm nextN, list (map ttypeTerm covered)]
  NSEC3 (NSEC3Data alg flags iter salt nextHashedOwner types) -> [TInt (nsec3DigestToInt alg), TInt (nsec3FlagsToInt flags), TInt iter, hexTerm salt, hexTerm nextHashedOwner, list (map ttypeTerm types) ]
  NSEC3PARAM alg flags iter salt -> [TInt (nsec3DigestToInt alg), TInt (nsec3FlagsToInt flags), TInt iter, hexTerm salt]
  DS (DSData tag alg digT dig) -> [TInt tag, algTerm alg, digestTerm digT, hexTerm dig]
  ZONEMD serial scheme hashAlgorithm digest -> [TInt serial, TInt scheme, TInt hashAlgorithm, hexTerm digest]

resolves :: Term a -> Term a -> Term a -> Term a -> Term a -> Term a -> Term a -> Term a -> Term a -> Term a
resolves servers qtype zone orgZone qname d alias ver adb = TFunctor resolvesSym [ servers, qtype, zone, orgZone, qname, d, alias, ver, adb ]

isResolves :: Term a -> Bool
isResolves (TFunctor n _) = n == resolvesSym
isResolves _ = False

resolvable :: Term a -> Term a -> Term a -> Term a
resolvable qtype qname ver = TFunctor resolvableSym [ qtype, qname, ver ]

referralZone :: Term a
referralZone = TAtom "referral"

top :: Term a
top = TFunctor "top" []

bot :: Term a
bot = TFunctor "bot" []

noVal :: Term a
noVal = TFunctor noValSym []

val :: Term a -> Term a
val = TFunctor valSym . (:[])

ad :: Int -> Term a
ad = TFunctor adSym . (:[]) . TInt

isName :: Term a -> Term a
isName = TFunctor isNameSym . (:[])

rrsigValid :: Term a -> Term a -> Term a -> Term a -> Term a
rrsigValid nam dat sig key  = TFunctor rrsigValidSym [ nam, dat, sig, key ]

digestValid :: Term a -> Term a -> Term a -> Term a
digestValid nam dnskeyTerm dsTerm = TFunctor digestValidSym [ nam, dnskeyTerm, dsTerm ]

nsecUnsigned :: Term a -> Term a -> Term a
nsecUnsigned nam nsecTerm = TFunctor nsecUnsignedSym [ nam, nsecTerm ]

closestEncloser :: Term a -> Term a -> Term a -> Term a -> Term a -> Term a
closestEncloser owner hashedEncloser encloserData otherHashed nonExData = TFunctor closestEncloserSym [ owner, hashedEncloser, encloserData, otherHashed, nonExData ]

nsec3Unsigned :: Term a -> Term a -> Term a -> Term a
nsec3Unsigned owner hashedOwner nsec3Data = TFunctor nsec3UnsignedSym [ owner, hashedOwner, nsec3Data ]

keyTag :: Term a -> Term a -> Term a
keyTag d tag = TFunctor keyTagSym [ d, tag ]

nameWithSynthesis :: ConstrainedName -> Fresh (STerm, [STerm])
nameWithSynthesis (Name (l NE.:| ls)) = case l of
  Wildcard cs -> do
    h <- freshVar "H"
    t <- freshVar "T"
    let nameT = listWithTail (reverse (h : exactlyNatoms ls)) t
    return (nameT, isName nameT : neqs h cs)
  _ -> return (list (reverse (exactlyNatoms (l:ls))), [])
  where
    neqs :: Term a -> [String] -> [Term a]
    neqs var = map ((var \=) . TAtom)

    exactlyNatoms :: [LabelConstraint String] -> [Term a]
    exactlyNatoms [] = []
    exactlyNatoms (Wildcard _ : t) = dnsWildcard : exactlyNatoms t
    exactlyNatoms (Exactly "" : t) = exactlyNatoms t
    exactlyNatoms (Exactly c : t) = TAtom c : exactlyNatoms t

nameTerm :: Name String -> Term a
nameTerm (Name (NE.toList -> ls)) = list (reverse $ map TAtom $ filter (not . null) ls)

nameWithoutSynthesis :: ConstrainedName -> Term a
nameWithoutSynthesis = nameTerm . toStringName

minLabelLengths :: Term a -> [Int]
minLabelLengths t =
  -- Drop tail because that could be empty.
  let (els, _) = collectListWithTail t
  -- (1:) because we do not include the root label in the name representation.
  in  1 : map labelLength els
  where
    labelLength :: Term a -> Int
    labelLength (TAtom l) = 1 + length l
    -- 2 because we don't permit empty labels within the name.
    labelLength (TVar _)  = 2
    labelLength _ = 0 -- Technically undefined

minNameLength :: Term a -> Int
minNameLength = sum . minLabelLengths

validLength :: Term a -> Bool
validLength (minLabelLengths -> ls)
  -- Max label length is 63, but count includes length byte. Thus, compare to 64.
  | any (> 64) ls = False
  | sum ls > 255 = False
  | otherwise = True

minTerm :: Term a -> Term a -> Term a -> Term a
minTerm a b c = TFunctor minSym [a, b, c]

minFacts :: [Term a]
minFacts = [minTerm (ad a) (ad b) (ad (min a b)) | a <- [0, 1], b <- [0, 1]]
