{-# LANGUAGE ScopedTypeVariables #-}

module Linear.Simplex.UtilSpec where

import Prelude hiding (EQ)

import Data.List (nub, (\\))
import qualified Data.Map as M
import Test.Hspec (Spec, describe, expectationFailure, it, shouldBe)
import Test.QuickCheck (Gen, Positive (..), choose, elements, forAll, listOf, property, resize, withMaxSuccess)

import Linear.Simplex.Types
  ( Dict
  , DictValue (..)
  , ObjectiveFunction (..)
  , PolyConstraint (..)
  , Tableau
  , TableauRow (..)
  , VarLitMapSum
  )
import Linear.Simplex.Util
  ( combineVarLitMapSums
  , foldVarLitMap
  , isMax
  , simplifySystem
  , tableauInDictionaryForm
  )

-- | Converts a 'Dict' to a 'Tableau'.
--  FIXME: maybe remove this line. The basic variables will have a coefficient of 1 in the 'Tableau'.
--
--  This is the inverse of 'tableauInDictionaryForm', used to test that round trip.
dictionaryFormToTableau :: Dict -> Tableau
dictionaryFormToTableau =
  M.mapWithKey
    ( \basicVar (DictValue {..}) ->
        TableauRow
          { lhs = M.insert basicVar 1 $ negate <$> varMapSum
          , rhs = constant
          }
    )

-- | The reference implementation of 'simplifySystem': reduce every constraint
--  against the constraints that follow it, then remove duplicates with 'nub'.
--
--  It is quadratic, and serves as the oracle for the equivalence property below.
simplifySystemReference :: [PolyConstraint] -> [PolyConstraint]
simplifySystemReference = nub . reduceSystem
  where
    reduceSystem :: [PolyConstraint] -> [PolyConstraint]
    reduceSystem [] = []
    -- Reduce LEQ with matching GEQ and EQ into EQ
    reduceSystem ((LEQ lhs rhs) : pcs) =
      let matchingConstraints =
            filter
              ( \case
                  GEQ lhs' rhs' -> lhs == lhs' && rhs == rhs'
                  EQ lhs' rhs' -> lhs == lhs' && rhs == rhs'
                  _ -> False
              )
              pcs
      in  if null matchingConstraints
            then LEQ lhs rhs : reduceSystem pcs
            else EQ lhs rhs : reduceSystem (pcs \\ matchingConstraints)
    -- Reduce GEQ with matching LEQ and EQ into EQ
    reduceSystem ((GEQ lhs rhs) : pcs) =
      let matchingConstraints =
            filter
              ( \case
                  LEQ lhs' rhs' -> lhs == lhs' && rhs == rhs'
                  EQ lhs' rhs' -> lhs == lhs' && rhs == rhs'
                  _ -> False
              )
              pcs
      in  if null matchingConstraints
            then GEQ lhs rhs : reduceSystem pcs
            else EQ lhs rhs : reduceSystem (pcs \\ matchingConstraints)
    -- Reduce EQ with matching LEQ and GEQ into EQ
    reduceSystem ((EQ lhs rhs) : pcs) =
      let matchingConstraints =
            filter
              ( \case
                  LEQ lhs' rhs' -> lhs == lhs' && rhs == rhs'
                  GEQ lhs' rhs' -> lhs == lhs' && rhs == rhs'
                  _ -> False
              )
              pcs
      in  if null matchingConstraints
            then EQ lhs rhs : reduceSystem pcs
            else EQ lhs rhs : reduceSystem (pcs \\ matchingConstraints)

-- | Constraint systems drawn from a deliberately tiny alphabet, so that
--  constraints share an @(lhs, rhs)@ key and every relation meets every other one.
genSmallSystem :: Gen [PolyConstraint]
genSmallSystem = resize 8 $ listOf genConstraint
  where
    genConstraint = do
      lhsVar <- elements [1, 2]
      rhsOffset <- choose (0, 1 :: Int)
      kindTag <- choose (0, 2 :: Int)
      let lhs = M.fromList [(lhsVar, 1)]
          rhs = fromIntegral rhsOffset
      pure $ case kindTag of
        0 -> LEQ lhs rhs
        1 -> GEQ lhs rhs
        _ -> EQ lhs rhs

-- | A 'VarLitMapSum' from generated pairs. QuickCheck has no generator for
--  'Var', so the keys are generated as 'Int's and turned into ids with 'abs':
--  converting a negative 'Int' to a 'Var' throws.
varLitMapSumFromPairs :: [(Int, Rational)] -> VarLitMapSum
varLitMapSumFromPairs pairs = M.fromList [(fromIntegral (abs k), v) | (k, v) <- pairs]

spec :: Spec
spec = do
  describe "isMax" $ do
    it "returns True for Max" $ do
      isMax (Max (M.fromList [(1, 1)])) `shouldBe` True

    it "returns False for Min" $ do
      isMax (Min (M.fromList [(1, 1)])) `shouldBe` False

    it "returns True for Max with empty coefficients" $ do
      isMax (Max M.empty) `shouldBe` True

    it "returns False for Min with empty coefficients" $ do
      isMax (Min M.empty) `shouldBe` False

  describe "simplifySystem" $ do
    describe "Unit tests" $ do
      it "returns empty list for empty input" $ do
        simplifySystem [] `shouldBe` []

      it "preserves a single LEQ constraint" $ do
        let c = LEQ (M.fromList [(1, 2)]) 10
        simplifySystem [c] `shouldBe` [c]

      it "preserves a single GEQ constraint" $ do
        let c = GEQ (M.fromList [(1, 1)]) 5
        simplifySystem [c] `shouldBe` [c]

      it "preserves a single EQ constraint" $ do
        let c = EQ (M.fromList [(1, 3)]) 15
        simplifySystem [c] `shouldBe` [c]

      it "reduces matching LEQ and GEQ into EQ" $ do
        let lhs = M.fromList [(1, 1)]
            rhs = 5
        simplifySystem [LEQ lhs rhs, GEQ lhs rhs] `shouldBe` [EQ lhs rhs]

      it "reduces matching GEQ and LEQ into EQ" $ do
        let lhs = M.fromList [(1, 1)]
            rhs = 5
        simplifySystem [GEQ lhs rhs, LEQ lhs rhs] `shouldBe` [EQ lhs rhs]

      it "keeps non-matching LEQ and GEQ separate" $ do
        let c1 = LEQ (M.fromList [(1, 1)]) 10
            c2 = GEQ (M.fromList [(1, 1)]) 5
        simplifySystem [c1, c2] `shouldBe` [c1, c2]

      it "removes duplicate constraints" $ do
        let c = LEQ (M.fromList [(1, 2)]) 10
        simplifySystem [c, c] `shouldBe` [c]

      it "reduces LEQ matching an existing EQ" $ do
        let lhs = M.fromList [(1, 1)]
            rhs = 5
        simplifySystem [LEQ lhs rhs, EQ lhs rhs] `shouldBe` [EQ lhs rhs]

      it "reduces GEQ matching an existing EQ" $ do
        let lhs = M.fromList [(1, 1)]
            rhs = 5
        simplifySystem [GEQ lhs rhs, EQ lhs rhs] `shouldBe` [EQ lhs rhs]

      it "keeps EQ and removes matching LEQ from rest" $ do
        let lhs = M.fromList [(1, 1)]
            rhs = 5
        simplifySystem [EQ lhs rhs, LEQ lhs rhs] `shouldBe` [EQ lhs rhs]

      it "preserves unrelated constraints alongside a reduction" $ do
        let lhs = M.fromList [(1, 1)]
            rhs = 5
            unrelated = GEQ (M.fromList [(2, 3)]) 7
        simplifySystem [LEQ lhs rhs, GEQ lhs rhs, unrelated]
          `shouldBe` [EQ lhs rhs, unrelated]

    describe "Properties" $ do
      it "idempotent: simplifying twice equals simplifying once" $
        property $
          \(constraints :: [(Int, Rational, Rational)]) ->
            let mkConstraint (tag, coeff, rhs) =
                  case tag `mod` 3 of
                    0 -> LEQ (M.fromList [(1, coeff)]) rhs
                    1 -> GEQ (M.fromList [(1, coeff)]) rhs
                    _ -> EQ (M.fromList [(1, coeff)]) rhs
                system = map mkConstraint constraints
            in  simplifySystem (simplifySystem system) == simplifySystem system

      it "never increases the number of constraints" $
        property $
          \(constraints :: [(Int, Rational, Rational)]) ->
            let mkConstraint (tag, coeff, rhs) =
                  case tag `mod` 3 of
                    0 -> LEQ (M.fromList [(1, coeff)]) rhs
                    1 -> GEQ (M.fromList [(1, coeff)]) rhs
                    _ -> EQ (M.fromList [(1, coeff)]) rhs
                system = map mkConstraint constraints
            in  length (simplifySystem system) <= length system

      it "matching LEQ and GEQ always produce EQ" $
        property $
          \(coeff :: Rational, rhs :: Rational) ->
            let lhs = M.fromList [(1, coeff)]
            in  simplifySystem [LEQ lhs rhs, GEQ lhs rhs] == [EQ lhs rhs]

      it "equals the reference implementation, order included, on random small systems" $
        withMaxSuccess 500 $
          forAll genSmallSystem $ \system ->
            simplifySystem system == simplifySystemReference system

  describe "dictionaryFormToTableau and tableauInDictionaryForm" $ do
    describe "Unit tests" $ do
      it "converts a simple dictionary entry to tableau form" $ do
        -- Dict: x₁ = 3 + 2*x₂ means DictValue {varMapSum = {2: 2}, constant = 3}
        -- Tableau: x₁ - 2*x₂ = 3 means TableauRow {lhs = {1: 1, 2: -2}, rhs = 3}
        let dict = M.fromList [(1, DictValue {varMapSum = M.fromList [(2, 2)], constant = 3})]
            tableau = dictionaryFormToTableau dict
        case M.lookup 1 tableau of
          Just row -> do
            row.lhs `shouldBe` M.fromList [(1, 1), (2, -2)]
            row.rhs `shouldBe` 3
          Nothing -> expectationFailure "Expected row for var 1"

      it "converts an empty dictionary to empty tableau" $ do
        dictionaryFormToTableau M.empty `shouldBe` M.empty

      it "converts a simple tableau entry to dictionary form" $ do
        -- Tableau: 1*x₁ + (-2)*x₂ = 3 means x₁ = 3 + 2*x₂
        let tableau = M.fromList [(1, TableauRow {lhs = M.fromList [(1, 1), (2, -2)], rhs = 3})]
            dict = tableauInDictionaryForm tableau
        case M.lookup 1 dict of
          Just entry -> do
            entry.varMapSum `shouldBe` M.fromList [(2, 2)]
            entry.constant `shouldBe` 3
          Nothing -> expectationFailure "Expected entry for var 1"

      it "converts an empty tableau to empty dictionary" $ do
        tableauInDictionaryForm M.empty `shouldBe` M.empty

    describe "Round-trip properties" $ do
      it "tableauInDictionaryForm . dictionaryFormToTableau is identity" $
        property $
          \(pairs :: [(Int, [(Int, Rational)], Rational)]) ->
            let mkEntry (var, coeffs, c) =
                  let basicVar = fromIntegral (abs var + 1)
                      coeffVar v = fromIntegral (abs v + 1000)
                      -- Ensure no coefficient var clashes with the basic var
                      safeCoeffs = filter (\(v, _) -> coeffVar v /= basicVar) coeffs
                  in  (basicVar, DictValue {varMapSum = M.fromList (map (\(v, coeff) -> (coeffVar v, coeff)) safeCoeffs), constant = c})
                dict = M.fromList (map mkEntry pairs)
                roundTripped = tableauInDictionaryForm (dictionaryFormToTableau dict)
            in  roundTripped == dict

      it "dictionaryFormToTableau . tableauInDictionaryForm is identity for well-formed tableaux" $
        property $
          \(var :: Positive Int, coeffPairs :: [(Positive Int, Rational)], c :: Rational) ->
            let basicVar = fromIntegral (getPositive var)
                -- Ensure basic var has coefficient 1 (well-formed tableau)
                otherCoeffs = M.fromList [(fromIntegral (getPositive v) + basicVar, coeff) | (v, coeff) <- coeffPairs]
                lhs = M.insert basicVar 1 otherCoeffs
                tableau = M.singleton basicVar (TableauRow {lhs = lhs, rhs = c})
                roundTripped = dictionaryFormToTableau (tableauInDictionaryForm tableau)
            in  roundTripped == tableau

  describe "combineVarLitMapSums" $ do
    describe "Unit tests" $ do
      it "combines two disjoint maps" $ do
        let m1 = M.fromList [(1, 3)]
            m2 = M.fromList [(2, 5)]
        combineVarLitMapSums m1 m2 `shouldBe` M.fromList [(1, 3), (2, 5)]

      it "sums values for overlapping keys" $ do
        let m1 = M.fromList [(1, 3), (2, 4)]
            m2 = M.fromList [(1, 7), (3, 1)]
        combineVarLitMapSums m1 m2 `shouldBe` M.fromList [(1, 10), (2, 4), (3, 1)]

      it "returns other map when one is empty" $ do
        let m = M.fromList [(1, 5)]
        combineVarLitMapSums M.empty m `shouldBe` m
        combineVarLitMapSums m M.empty `shouldBe` m

      it "returns empty for two empty maps" $ do
        combineVarLitMapSums M.empty M.empty `shouldBe` (M.empty :: VarLitMapSum)

    describe "Properties" $ do
      it "is commutative" $
        property $
          \(pairs1 :: [(Int, Rational)], pairs2 :: [(Int, Rational)]) ->
            let m1 = varLitMapSumFromPairs pairs1
                m2 = varLitMapSumFromPairs pairs2
            in  combineVarLitMapSums m1 m2 == combineVarLitMapSums m2 m1

      it "has empty map as identity" $
        property $
          \(pairs :: [(Int, Rational)]) ->
            let m = varLitMapSumFromPairs pairs
            in  combineVarLitMapSums m M.empty == m
                  && combineVarLitMapSums M.empty m == m

      it "is associative" $
        property $
          \(p1 :: [(Int, Rational)], p2 :: [(Int, Rational)], p3 :: [(Int, Rational)]) ->
            let m1 = varLitMapSumFromPairs p1
                m2 = varLitMapSumFromPairs p2
                m3 = varLitMapSumFromPairs p3
            in  combineVarLitMapSums (combineVarLitMapSums m1 m2) m3
                  == combineVarLitMapSums m1 (combineVarLitMapSums m2 m3)

  describe "foldVarLitMap" $ do
    describe "Unit tests" $ do
      it "returns the single map for a singleton list" $ do
        let m = M.fromList [(1, 5), (2, 3)]
        foldVarLitMap [m] `shouldBe` m

      it "combines two maps" $ do
        let m1 = M.fromList [(1, 3)]
            m2 = M.fromList [(1, 7), (2, 4)]
        foldVarLitMap [m1, m2] `shouldBe` M.fromList [(1, 10), (2, 4)]

      it "combines three maps" $ do
        let m1 = M.fromList [(1, 1)]
            m2 = M.fromList [(1, 2), (2, 3)]
            m3 = M.fromList [(2, 7), (3, 5)]
        foldVarLitMap [m1, m2, m3] `shouldBe` M.fromList [(1, 3), (2, 10), (3, 5)]

      it "returns the zero expression for an empty list" $ do
        foldVarLitMap [] `shouldBe` M.empty

    describe "Properties" $ do
      it "folding a singleton list is identity" $
        property $
          \(pairs :: [(Int, Rational)]) ->
            let m = varLitMapSumFromPairs pairs
            in  foldVarLitMap [m] == m

      it "folding two maps equals combineVarLitMapSums" $
        property $
          \(p1 :: [(Int, Rational)], p2 :: [(Int, Rational)]) ->
            let m1 = varLitMapSumFromPairs p1
                m2 = varLitMapSumFromPairs p2
            in  foldVarLitMap [m1, m2] == combineVarLitMapSums m1 m2
