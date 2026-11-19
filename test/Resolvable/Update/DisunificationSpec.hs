{-# LANGUAGE ViewPatterns #-}
module Resolvable.Update.DisunificationSpec
  ( tests
  , q
  , qC ) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Resolvable.Consequences
import qualified Resolvable.Constraint.Store as Store
import Resolvable.Prolog.Core
import Resolvable.Update.Disunification (constraintClosed, withouts)

import Control.Monad (foldM)
import Data.Char (isUpper)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)

tests :: TestTree
tests =
  testGroup
    "Resolvable.Update.Disunification"
    [ testGroup "constraint closed" constraintClosedTests
    , testGroup "disunification" minusTests ]

constraintClosedTests :: [TestTree]
constraintClosedTests =
  [ testCase "constraint-closed" $
      constraintClosed (factWithBody (TFunctor "p" [TVar "X"]) [isName (TVar "X")]) @?= True
  , testCase "not constraint-closed" $
      constraintClosed (factWithBody (TFunctor "p" [TVar "X"]) [isName (TVar "Y")]) @?= False
  , testCase "universal quantifier is constraint-closed" $
      constraintClosed (factWithBody (TFunctor "p" [TAtom "a"]) [TForAll ["X"] (isName (TVar "X"))]) @?= True
  ]

factWithBody :: STerm -> [STerm] -> Fact
factWithBody headTerm constraints = Fact headTerm (store constraints)

minusTests :: [TestTree]
minusTests =
  map mkTestCase
    [ ( q ["com", "a"]
      , [q ["com", "X"]]
      , [] )
    , ( q ["com", "a"]
      , [q ["com", "a"]]
      , [] )
    , ( q ["com", "a"]
      , [q ["com", "b"]]
      , [ q ["com", "a"] ] )
    , ( q ["com", "a"]
      , [qC ["com", "X"] ["X" != "a"]]
      , [ q ["com", "a"] ] )
    , ( q ["com", "a"]
      , [qC ["com", "X", "Y"] ["X" != "*"]]
      , [ q ["com", "a"] ] )
    , ( q ["com", "a"]
      , [qTail ["com", "H"] "T" ["H" != "*"]]
      , [] )
    , ( q ["com", "*"]
      , [qTail ["com", "H"] "T" ["H" != "*"]]
      , [ q ["com", "*"] ] )
    , ( q ["com", "*"]
      , [qTail ["com", "H"] "T" ["H" != "*"], q ["com", "*"]]
      , [] )
    , ( q ["com", "X"]
      , [q ["net", "a"]]
      , [ q ["com", "V0"] ] )
    , ( q ["com", "X"]
      , [q ["com", "a"]]
      , [ qC ["com", "V0"] ["V0" != "a"] ] )
    , ( qC ["com", "X"] ["X" != "a"]
      , [q ["com", "a"]]
      , [ qC ["com", "V0"] ["V0" != "a"] ] )
    , ( qC ["com", "X"] ["X" != "a"]
      , [q ["com", "b"]]
      , [ qC ["com", "V0"] ["V0" != "a", "V0" != "b"] ] )
    , ( qC ["com", "X"] ["X" != "a"]
      , [q ["com", "Y"]]
      , [] )
    , ( qC ["com", "X"] ["X" != "a"]
      , [qC ["com", "Y"] ["Y" != "a"]]
      , [] )
    , ( qC ["com", "X"] ["X" != "a"]
      , [qC ["com", "Y"] ["Y" != "a", "Y" != "b"]]
      , [ q ["com", "b"] ] )
    , ( q ["com", "X", "Y"]
      , [q ["com", "a", "b"]]
      , [ qC ["com", "V0", "V1"] ["V0" != "a"], qC ["com", "V0", "V1"] ["V1" != "b"] ] )
    , ( q ["com", "X", "Y"]
      , [ qC ["com", "a", "Z"] ["Z" != "b"] ]
      , [ qC ["com", "V0", "V1"] ["V0" != "a"], q ["com", "a", "b"] ] )
    , ( q ["com", "X"]
      , [qC ["com", "Y"] [isName (TVar "Y")]]
      , [ qC ["com", "V1"] [nott (isName (TVar "V1"))] ] )
    , ( qC ["com", "X"] [isName (TVar "X")]
      , [qC ["com", "Y"] [isName (TVar "Y")]]
      , [] )
    ]
  where
    mkTestCase (q', n, expected) =
      testCase (show q' ++ " without " ++ intercalate " and " (map show n)) $
        withouts q' n @?= expected

q :: [String] -> Fact
q = (`qC` [])

labelList :: [String] -> STerm
labelList = list . map fromString

qC :: [String] -> [STerm] -> Fact
qC (labelList -> ls) neqs =
  Fact (TFunctor "p" [ls]) (store neqs)

qTail :: [String] -> String -> [STerm] -> Fact
qTail (map fromString -> ts) (fromString -> tailVar) neqs =
  Fact (TFunctor "p" [listWithTail ts tailVar]) (store neqs)

store :: [STerm] -> Store.ConstraintStore
store = fromMaybe (error "invalid test constraints") . foldM Store.add Store.empty

(!=) :: String -> String -> STerm
a != b = fromString a \= fromString b

fromString :: String -> STerm
fromString "" = undefined
fromString s@(h:_)
  | isUpper h = TVar s
  | otherwise = TAtom s
