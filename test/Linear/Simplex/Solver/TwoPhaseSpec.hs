{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Linear.Simplex.Solver.TwoPhaseSpec where

import Prelude hiding (EQ)

import Control.Exception (evaluate)
import Control.Monad.Logger
  ( LogLevel (LevelInfo)
  , fromLogStr
  , runLoggingT
  , runNoLoggingT
  , runWriterLoggingT
  )
import Data.Functor.Identity (runIdentity)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map as M
import Data.Maybe (isJust)
import Data.Ratio ((%))
import qualified Data.Set as Set
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8)
import System.Timeout (timeout)

import Test.Hspec (Spec, describe, errorCall, expectationFailure, it, shouldBe, shouldSatisfy, shouldThrow)
import Test.QuickCheck (NonEmptyList (..), Positive (..), property, (==>))

import Linear.Simplex.Prettify (prettyShowObjectiveFunction, prettyShowPolyConstraint, prettyShowVarLitMapSum)
import Linear.Simplex.Solver.SpecSupport
  ( expectInfeasible
  , expectOptimal
  , expectOptimalValues
  , expectOutcomes
  , expectUnbounded
  , solveNonNeg
  , solveWith
  )
import Linear.Simplex.Solver.TwoPhase
  ( applyShiftToConstraint
  , applyShiftToObjective
  , applySplitToConstraint
  , applySplitToObjective
  , applyTransform
  , applyTransformToConstraints
  , applyTransformToObjective
  , applyTransforms
  , collectAllVars
  , computeObjective
  , findFeasibleSolution
  , findFeasibleSolutionReserving
  , generateTransform
  , getTransform
  , optimizeFeasibleSystem
  , optimizeFurther
  , pivot
  , postprocess
  , preprocess
  , shiftVarInMap
  , splitVarInMap
  , twoPhaseSimplex
  , unapplyTransformToVarMap
  , unapplyTransformsToVarMap
  )
import Linear.Simplex.Types
  ( Dict
  , DictValue (..)
  , FeasibleSystem (..)
  , FurtherObjectiveError (..)
  , ObjectiveFunction (..)
  , ObjectiveResult (..)
  , OptimisationOutcome (..)
  , PolyConstraint (..)
  , SimplexResult (..)
  , VarDomainMap (..)
  , VarTransform (..)
  , boundedRange
  , lowerBoundOnly
  , nonNegative
  , unbounded
  , upperBoundOnly
  )

spec :: Spec
spec = do
  describe "Bland's anti-cycling rule" $ do
    let -- a, b, c, d, z, in that order. The old pivot policy repeats a
        -- six-pivot cycle on this bounded, feasible variant of Beale's LP.
        constraints =
          [ LEQ (M.singleton 2 1) 1
          , LEQ (M.fromList [(1, -3 % 2), (2, 1 % 2), (3, 1), (4, -1 % 2)]) 0
          , LEQ (M.fromList [(1, -11 % 2), (2, 1 % 2), (3, 9), (4, -5 % 2)]) 0
          , LEQ (M.fromList [(1, 57), (2, -10), (3, 24), (4, 9), (5, 1)]) 0
          ]
        domainMap = VarDomainMap $ M.fromList [(v, boundedRange 0 10) | v <- [1 .. 5]]
        assertFeasible varMap = do
          mapM_ (\v -> M.findWithDefault 0 v varMap `shouldSatisfy` (\x -> 0 <= x && x <= 10)) [1 .. 5]
          mapM_ (\constraint -> computeObjective (Max constraint.lhs) varMap `shouldSatisfy` (<= constraint.rhs)) constraints
        -- Force the whole result inside the timeout: timing only construction
        -- of a lazy result would not guard against a nonterminating solver.
        withinTimeout action = timeout 5000000 $ do
          result <- action
          _ <- evaluate (length (show result))
          pure result

    it "terminates on a bounded cycling LP and preserves each objective optimum" $ do
      let objectives = [Max (M.singleton 5 1), Min (M.singleton 5 (-1)), Min (M.singleton 5 1)]
      actual <- withinTimeout $ runNoLoggingT $ twoPhaseSimplex domainMap objectives constraints
      case actual of
        Nothing -> expectationFailure "Solver timed out after five seconds on the bounded cycling LP"
        Just (SimplexResult (Just _) results _ _) -> do
          map (.objectiveFunction) results `shouldBe` objectives
          -- The second constraint implies d >= b - 3a + 2c, hence
          -- z <= b - 30a - 42c <= 1. (a,b,c,d,z)=(0,1,0,1,1)
          -- attains that bound; the origin attains min z = 0.
          mapM_
            ( \(ObjectiveResult obj outcome, expected) -> case outcome of
                Optimal varMap -> do
                  assertFeasible varMap
                  computeObjective obj varMap `shouldBe` expected
                Unbounded -> expectationFailure "A bounded cycling LP was reported unbounded"
            )
            (zip results [1, -1, 0])
        Just result -> expectationFailure $ "Expected a feasible cycling LP, got " ++ show result

    it "also terminates when the public phase-one and phase-two APIs are called separately" $ do
      let bounds = [LEQ (M.singleton v 1) 10 | v <- [1 .. 5]]
          obj = Max (M.singleton 5 1)
      actual <- withinTimeout $ runNoLoggingT $ do
        feasible <- findFeasibleSolution (constraints ++ bounds)
        traverse (optimizeFeasibleSystem obj) feasible
      case actual of
        Just (Just (Optimal varMap)) -> do
          assertFeasible varMap
          computeObjective obj varMap `shouldBe` 1
        Nothing -> expectationFailure "Separate solver phases timed out after five seconds on the cycling LP"
        Just result -> expectationFailure $ "Expected an optimum from the separate solver phases, got " ++ show result

    it "chooses the least entering index and least tied leaving index during phase one" $ do
      -- The artificial objective has coefficients 3 for x1 and 6 for x2.
      -- Both artificial rows (x3 and x4) have ratio zero. Bland chooses
      -- x1 to enter and x3 to leave. Cleanup then removes redundant x4.
      -- Observe the pivot choices before cleanup removes that basis evidence.
      pivotLines <- newIORef []
      actual <-
        withinTimeout $
          runLoggingT
            ( findFeasibleSolution
                [ EQ (M.fromList [(1, 1), (2, 2)]) 0
                , EQ (M.fromList [(1, 2), (2, 4)]) 0
                ]
            )
            ( \_ _ _ message -> do
                let text = decodeUtf8 (fromLogStr message)
                -- Only actual pivots report an entering variable; the final
                -- optimality line does not, so this counts pivots, not recursion.
                if "simplexPivot: pivot " `Text.isInfixOf` text && "entering " `Text.isInfixOf` text
                  then modifyIORef' pivotLines (++ [text])
                  else pure ()
            )
      pivots <- readIORef pivotLines
      length pivots `shouldBe` 1
      pivots `shouldSatisfy` all (Text.isPrefixOf "simplexPivot: pivot 1: entering 1, leaving 3, objective constant ")
      case actual of
        Just (Just feasible) -> do
          M.keys (M.delete feasible.objectiveVar feasible.dict) `shouldBe` [1]
          feasible.artificialVars `shouldBe` [3, 4]
        Nothing -> expectationFailure "Degenerate phase one timed out after five seconds"
        Just Nothing -> expectationFailure "The origin satisfies both degenerate equalities"

    it "excludes a retained objective row from the leaving-variable ratio test" $ do
      -- x2 = 1 - x1 is the constraint; the retained objective x3 = -x1
      -- imposes no nonnegativity restriction on x1 when maximizing x1.
      let feasible =
            FeasibleSystem
              { dict = M.fromList [(2, DictValue (M.singleton 1 (-1)) 1), (3, DictValue (M.singleton 1 (-1)) 0)]
              , slackVars = [2]
              , artificialVars = []
              , objectiveVar = 3
              }
          obj = Max (M.singleton 1 1)
      actual <- withinTimeout $ runNoLoggingT $ optimizeFeasibleSystem obj feasible
      case actual of
        Just (Optimal varMap) -> computeObjective obj varMap `shouldBe` 1
        Nothing -> expectationFailure "Optimization with a retained objective row timed out"
        Just Unbounded -> expectationFailure "The actual constraint bounds x1 by one"

    it "keeps zero artificial basic variables fixed when optimizing the original system" $ do
      let domains = VarDomainMap $ M.fromList [(v, boundedRange 1 2) | v <- [1, 2]]
          objectives = concat [[Min (M.singleton v 1), Max (M.singleton v 1)] | v <- [1, 2]]
          cornerConstraints =
            [ LEQ (M.fromList [(1, 1), (2, 1)]) 2
            , LEQ (M.fromList [(1, 2), (2, 2)]) 5
            ]
      actual <- withinTimeout $ runNoLoggingT $ twoPhaseSimplex domains objectives cornerConstraints
      case actual of
        Just (SimplexResult (Just feasible) results _ _) -> do
          -- x1,x2 >= 1 and x1+x2 <= 2 force the unique point (1,1).
          -- A residual artificial basic must not relax either lower bound.
          map (.objectiveFunction) results `shouldBe` objectives
          mapM_
            ( \(ObjectiveResult obj outcome) -> case outcome of
                Optimal varMap -> do
                  [M.findWithDefault 0 v varMap | v <- [1, 2]] `shouldBe` [1, 1]
                  computeObjective obj varMap `shouldBe` 1
                Unbounded -> expectationFailure "The unique feasible point cannot yield an unbounded objective"
            )
            results
          M.keys feasible.dict `shouldSatisfy` all (`notElem` feasible.artificialVars)
          mapM_ (\row -> M.keys row.varMapSum `shouldSatisfy` all (`notElem` feasible.artificialVars)) (M.elems feasible.dict)
        Nothing -> expectationFailure "The unique feasible point LP timed out"
        Just result -> expectationFailure $ "Expected the unique feasible point (1,1), got " ++ show result

    it "drops only redundant zero rows when removing artificial basic variables" $ do
      let domains = VarDomainMap $ M.fromList [(v, nonNegative) | v <- [1, 2]]
          objectives = concat [[Min (M.singleton v 1), Max (M.singleton v 1)] | v <- [1, 2]]
          redundantEqualities =
            [ EQ (M.fromList [(1, 1), (2, 1)]) 1
            , EQ (M.fromList [(1, 2), (2, 2)]) 2
            , EQ (M.fromList [(1, 3), (2, 3)]) 3
            ]
      actual <- withinTimeout $ runNoLoggingT $ twoPhaseSimplex domains objectives redundantEqualities
      case actual of
        Just (SimplexResult (Just feasible) results _ _) -> do
          M.size (M.delete feasible.objectiveVar feasible.dict) `shouldBe` 1
          map (.objectiveFunction) results `shouldBe` objectives
          mapM_
            ( \(ObjectiveResult obj outcome, expected) -> case outcome of
                Optimal varMap -> do
                  let values = [M.findWithDefault 0 v varMap | v <- [1, 2]]
                  values `shouldSatisfy` all (>= 0)
                  sum values `shouldBe` 1
                  computeObjective obj varMap `shouldBe` expected
                Unbounded -> expectationFailure "The retained equality bounds both variables"
            )
            (zip results [0, 1, 0, 1])
        Nothing -> expectationFailure "The redundant equalities timed out"
        Just result -> expectationFailure $ "Expected feasible redundant equalities, got " ++ show result

    it "can remove an artificial basic by pivoting on a negative coefficient" $ do
      -- Phase one first pivots x1 into the x3 row, leaving x4 = -x2 + x3
      -- and x5 = 2*x2 + x3. The phase-one objective is already optimal.
      -- Cleanup encounters x4 first and must accept its negative x2 coefficient.
      actual <- withinTimeout $ runNoLoggingT $ do
        feasible <-
          findFeasibleSolution
            [ EQ (M.fromList [(1, 1), (2, 2)]) 0
            , EQ (M.fromList [(1, 1), (2, 3)]) 0
            , EQ (M.singleton 1 1) 0
            ]
        traverse (optimizeFeasibleSystem (Max (M.singleton 2 1))) feasible
      case actual of
        Just (Just (Optimal varMap)) ->
          [M.findWithDefault 0 v varMap | v <- [1, 2]] `shouldBe` [0, 0]
        Nothing -> expectationFailure "Cleanup with a negative pivot coefficient timed out"
        Just result -> expectationFailure $ "Expected the origin as the unique feasible point, got " ++ show result

  describe "logging and monad requirements" $ do
    -- Page 50 LP of 'Linear and Integer Programming Made Easy': Max 3x1 + 5x2
    -- needs at least one phase-two pivot to reach x1=3, x2=4.
    let obj = Max (M.fromList [(1, 3), (2, 5)])
        constraints =
          [ LEQ (M.fromList [(1, 3), (2, 1)]) 15
          , LEQ (M.fromList [(1, 1), (2, 1)]) 7
          , LEQ (M.fromList [(2, 1)]) 4
          , LEQ (M.fromList [(1, -1), (2, 2)]) 6
          ]
        domainMap = VarDomainMap $ M.fromSet (const nonNegative) (collectAllVars [obj] constraints)

    it "runs in a pure monad" $ do
      -- 'twoPhaseSimplex' only needs 'MonadLogger', so a pure 'Identity' run
      -- with logging switched off has to solve the problem identically.
      let result = runIdentity $ runNoLoggingT $ twoPhaseSimplex domainMap [obj] constraints
      case result of
        SimplexResult (Just _) [ObjectiveResult _ (Optimal varMap)] _ _ -> do
          varMap `shouldBe` M.fromList [(1, 3), (2, 4)]
          computeObjective obj varMap `shouldBe` 29
        SimplexResult Nothing _ _ _ -> expectationFailure "Expected optimal but got infeasible"
        _ -> expectationFailure $ "Unexpected result from the pure solver run: " ++ show result

    it "logs one line per pivot at Info with no dictionary dumps" $ do
      let (result, logs) = runIdentity $ runWriterLoggingT $ twoPhaseSimplex domainMap [obj] constraints
          infoLines =
            [ decodeUtf8 (fromLogStr message)
            | (_, _, level, message) <- logs
            , level == LevelInfo
            ]
      infoLines `shouldSatisfy` any (Text.isInfixOf "simplexPivot: pivot 1:")
      -- A dictionary dump is 'show'n, so it is the only Info text that can
      -- mention the row type.
      infoLines `shouldSatisfy` all (not . Text.isInfixOf "DictValue")
      case result of
        SimplexResult (Just _) [ObjectiveResult _ (Optimal varMap)] _ _ -> varMap `shouldBe` M.fromList [(1, 3), (2, 4)]
        SimplexResult Nothing _ _ _ -> expectationFailure "Expected optimal but got infeasible"
        _ -> expectationFailure $ "Unexpected result from the logged run: " ++ show result

  describe "twoPhaseSimplex" $ do
    -- From page 50 of 'Linear and Integer Programming Made Easy'
    describe "From 'Linear and Integer Programming Made Easy' (page 50)" $ do
      it "Max 3x₁ + 5x₂ with LEQ constraints: obj=29, x₁=3, x₂=4" $ do
        let obj = Max (M.fromList [(1, 3), (2, 5)])
            constraints =
              [ LEQ (M.fromList [(1, 3), (2, 1)]) 15
              , LEQ (M.fromList [(1, 1), (2, 1)]) 7
              , LEQ (M.fromList [(2, 1)]) 4
              , LEQ (M.fromList [(1, -1), (2, 2)]) 6
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 3), (2, 4)]) 29 actualResult

      it "Min 3x₁ + 5x₂ with LEQ constraints: obj=0" $ do
        let obj = Min (M.fromList [(1, 3), (2, 5)])
            constraints =
              [ LEQ (M.fromList [(1, 3), (2, 1)]) 15
              , LEQ (M.fromList [(1, 1), (2, 1)]) 7
              , LEQ (M.fromList [(2, 1)]) 4
              , LEQ (M.fromList [(1, -1), (2, 2)]) 6
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj M.empty 0 actualResult

      it "Max 3x₁ + 5x₂ with GEQ constraints: unbounded" $ do
        let obj = Max (M.fromList [(1, 3), (2, 5)])
            constraints =
              [ GEQ (M.fromList [(1, 3), (2, 1)]) 15
              , GEQ (M.fromList [(1, 1), (2, 1)]) 7
              , GEQ (M.fromList [(2, 1)]) 4
              , GEQ (M.fromList [(1, -1), (2, 2)]) 6
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectUnbounded actualResult

      it "Min 3x₁ + 5x₂ with GEQ constraints: obj=237/7, x₁=24/7, x₂=33/7" $ do
        let obj = Min (M.fromList [(1, 3), (2, 5)])
            constraints =
              [ GEQ (M.fromList [(1, 3), (2, 1)]) 15
              , GEQ (M.fromList [(1, 1), (2, 1)]) 7
              , GEQ (M.fromList [(2, 1)]) 4
              , GEQ (M.fromList [(1, -1), (2, 2)]) 6
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 24 % 7), (2, 33 % 7)]) (237 % 7) actualResult

    -- From https://www.eng.uwaterloo.ca/~syde05/phase1.pdf (requires two phases)
    describe "From eng.uwaterloo.ca phase1.pdf (requires two phases)" $ do
      it "Max x₁ - x₂ + x₃ with LEQ constraints: obj=3/5, x₂=14/5, x₃=17/5" $ do
        let obj = Max (M.fromList [(1, 1), (2, -1), (3, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 2), (2, -1), (3, 2)]) 4
              , LEQ (M.fromList [(1, 2), (2, -3), (3, 1)]) (-5)
              , LEQ (M.fromList [(1, -1), (2, 1), (3, -2)]) (-1)
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 14 % 5), (3, 17 % 5)]) (3 % 5) actualResult

      it "Min x₁ - x₂ + x₃ with LEQ constraints: unbounded" $ do
        let obj = Min (M.fromList [(1, 1), (2, -1), (3, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 2), (2, -1), (3, 2)]) 4
              , LEQ (M.fromList [(1, 2), (2, -3), (3, 1)]) (-5)
              , LEQ (M.fromList [(1, -1), (2, 1), (3, -2)]) (-1)
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectUnbounded actualResult

      it "Max x₁ - x₂ + x₃ with GEQ constraints: obj=1, x₁=3, x₂=2" $ do
        let obj = Max (M.fromList [(1, 1), (2, -1), (3, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 2), (2, -1), (3, 2)]) 4
              , GEQ (M.fromList [(1, 2), (2, -3), (3, 1)]) (-5)
              , GEQ (M.fromList [(1, -1), (2, 1), (3, -2)]) (-1)
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 3), (2, 2)]) 1 actualResult

      it "Min x₁ - x₂ + x₃ with GEQ constraints: obj=-1/4, x₁=17/4, x₂=9/2" $ do
        let obj = Min (M.fromList [(1, 1), (2, -1), (3, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 2), (2, -1), (3, 2)]) 4
              , GEQ (M.fromList [(1, 2), (2, -3), (3, 1)]) (-5)
              , GEQ (M.fromList [(1, -1), (2, 1), (3, -2)]) (-1)
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 17 % 4), (2, 9 % 2)]) ((-1) % 4) actualResult

    -- From page 49 of 'Linear and Integer Programming Made Easy' (requires two phases)
    describe "From 'Linear and Integer Programming Made Easy' (page 49, requires two phases)" $ do
      it "Min x₁ + x₂ + 2x₃ + x₄ with EQ constraints: obj=5, x₃=2, x₄=1" $ do
        let obj = Min (M.fromList [(1, 1), (2, 1), (3, 2), (4, 1)])
            constraints =
              [ EQ (M.fromList [(1, 1), (3, 2), (4, -2)]) 2
              , EQ (M.fromList [(2, 1), (3, 1), (4, 4)]) 6
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(3, 2), (4, 1)]) 5 actualResult

      it "Max x₁ + x₂ + 2x₃ + x₄ with EQ constraints: obj=8, x₁=2, x₂=6" $ do
        let obj = Max (M.fromList [(1, 1), (2, 1), (3, 2), (4, 1)])
            constraints =
              [ EQ (M.fromList [(1, 1), (3, 2), (4, -2)]) 2
              , EQ (M.fromList [(2, 1), (3, 1), (4, 4)]) 6
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 2), (2, 6)]) 8 actualResult

    -- From page 52 of 'Linear and Integer Programming Made Easy'
    describe "From 'Linear and Integer Programming Made Easy' (page 52)" $ do
      it "Max -2x₃ + 2x₄ + x₅ with EQ constraints: obj=20, x₃=6, x₄=16" $ do
        let obj = Max (M.fromList [(3, -2), (4, 2), (5, 1)])
            constraints =
              [ EQ (M.fromList [(3, -2), (4, 1), (5, 1)]) 4
              , EQ (M.fromList [(3, 3), (4, -1), (5, 2)]) 2
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(3, 6), (4, 16)]) 20 actualResult

      it "Min -2x₃ + 2x₄ + x₅ with EQ constraints: obj=6, x₄=2, x₅=2" $ do
        let obj = Min (M.fromList [(3, -2), (4, 2), (5, 1)])
            constraints =
              [ EQ (M.fromList [(3, -2), (4, 1), (5, 1)]) 4
              , EQ (M.fromList [(3, 3), (4, -1), (5, 2)]) 2
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(4, 2), (5, 2)]) 6 actualResult

    -- From page 59 of 'Linear and Integer Programming Made Easy' (requires two phases)
    describe "From 'Linear and Integer Programming Made Easy' (page 59, requires two phases)" $ do
      it "Max 2x₁ + x₂: obj=150, x₂=150" $ do
        let obj = Max (M.fromList [(1, 2), (2, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 4), (2, 1)]) 150
              , LEQ (M.fromList [(1, 2), (2, -3)]) (-40)
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 150)]) 150 actualResult

      it "Min 2x₁ + x₂: obj=40/3, x₂=40/3" $ do
        let obj = Min (M.fromList [(1, 2), (2, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 4), (2, 1)]) 150
              , LEQ (M.fromList [(1, 2), (2, -3)]) (-40)
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 40 % 3)]) (40 % 3) actualResult

      it "Max 2x₁ + x₂ with GEQ constraints: unbounded" $ do
        let obj = Max (M.fromList [(1, 2), (2, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 4), (2, 1)]) 150
              , GEQ (M.fromList [(1, 2), (2, -3)]) (-40)
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectUnbounded actualResult

      it "Min 2x₁ + x₂ with GEQ constraints: obj=75, x₁=75/2" $ do
        let obj = Min (M.fromList [(1, 2), (2, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 4), (2, 1)]) 150
              , GEQ (M.fromList [(1, 2), (2, -3)]) (-40)
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 75 % 2)]) 75 actualResult

    -- From page 59 of 'Linear and Integer Programming Made Easy'
    describe "From 'Linear and Integer Programming Made Easy' (page 59)" $ do
      it "Min -6x₁ - 4x₂ + 2x₃: obj=-120, x₁=20" $ do
        let obj = Min (M.fromList [(1, -6), (2, -4), (3, 2)])
            constraints =
              [ LEQ (M.fromList [(1, 1), (2, 1), (3, 4)]) 20
              , LEQ (M.fromList [(2, -5), (3, 5)]) 100
              , LEQ (M.fromList [(1, 1), (3, 1), (1, 1)]) 400
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 20)]) (-120) actualResult

      it "Max -6x₁ - 4x₂ + 2x₃: obj=10, x₃=5" $ do
        let obj = Max (M.fromList [(1, -6), (2, -4), (3, 2)])
            constraints =
              [ LEQ (M.fromList [(1, 1), (2, 1), (3, 4)]) 20
              , LEQ (M.fromList [(2, -5), (3, 5)]) 100
              , LEQ (M.fromList [(1, 1), (3, 1), (1, 1)]) 400
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(3, 5)]) 10 actualResult

      it "Min -6x₁ - 4x₂ + 2x₃ with GEQ constraints: unbounded" $ do
        let obj = Min (M.fromList [(1, -6), (2, -4), (3, 2)])
            constraints =
              [ GEQ (M.fromList [(1, 1), (2, 1), (3, 4)]) 20
              , GEQ (M.fromList [(2, -5), (3, 5)]) 100
              , GEQ (M.fromList [(1, 1), (3, 1), (1, 1)]) 400
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectUnbounded actualResult

      it "Max -6x₁ - 4x₂ + 2x₃ with GEQ constraints: unbounded" $ do
        let obj = Max (M.fromList [(1, -6), (2, -4), (3, 2)])
            constraints =
              [ GEQ (M.fromList [(1, 1), (2, 1), (3, 4)]) 20
              , GEQ (M.fromList [(2, -5), (3, 5)]) 100
              , GEQ (M.fromList [(1, 1), (3, 1), (1, 1)]) 400
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectUnbounded actualResult

    -- From page 59 of 'Linear and Integer Programming Made Easy'
    describe "From 'Linear and Integer Programming Made Easy' (page 59)" $ do
      it "Max 3x₁ + 5x₂ + 2x₃: obj=250, x₂=50" $ do
        let obj = Max (M.fromList [(1, 3), (2, 5), (3, 2)])
            constraints =
              [ LEQ (M.fromList [(1, 5), (2, 1), (3, 4)]) 50
              , LEQ (M.fromList [(1, 1), (2, -1), (3, 1)]) 150
              , LEQ (M.fromList [(1, 2), (2, 1), (3, 2)]) 100
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 50)]) 250 actualResult

      it "Min 3x₁ + 5x₂ + 2x₃: obj=0" $ do
        let obj = Min (M.fromList [(1, 3), (2, 5), (3, 2)])
            constraints =
              [ LEQ (M.fromList [(1, 5), (2, 1), (3, 4)]) 50
              , LEQ (M.fromList [(1, 1), (2, -1), (3, 1)]) 150
              , LEQ (M.fromList [(1, 2), (2, 1), (3, 2)]) 100
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj M.empty 0 actualResult

      it "Max 3x₁ + 5x₂ + 2x₃ with GEQ constraints: unbounded" $ do
        let obj = Max (M.fromList [(1, 3), (2, 5), (3, 2)])
            constraints =
              [ GEQ (M.fromList [(1, 5), (2, 1), (3, 4)]) 50
              , GEQ (M.fromList [(1, 1), (2, -1), (3, 1)]) 150
              , GEQ (M.fromList [(1, 2), (2, 1), (3, 2)]) 100
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectUnbounded actualResult

      it "Min 3x₁ + 5x₂ + 2x₃ with GEQ constraints: obj=300, x₃=150" $ do
        let obj = Min (M.fromList [(1, 3), (2, 5), (3, 2)])
            constraints =
              [ GEQ (M.fromList [(1, 5), (2, 1), (3, 4)]) 50
              , GEQ (M.fromList [(1, 1), (2, -1), (3, 1)]) 150
              , GEQ (M.fromList [(1, 2), (2, 1), (3, 2)]) 100
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(3, 150)]) 300 actualResult

    describe "Simple single/two variable tests" $ do
      it "Max x₁ with x₁ <= 15: obj=15, x₁=15" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 15
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 15)]) 15 actualResult

      it "Max 2x₁ with mixed constraints: obj=20, x₁=10, x₂=10" $ do
        let obj = Max (M.fromList [(1, 2)])
            constraints =
              [ LEQ (M.fromList [(1, 2)]) 20
              , GEQ (M.fromList [(2, 1)]) 10
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 10), (2, 10)]) 20 actualResult

      it "Min x₁ with x₁ <= 15: obj=0" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 15
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj M.empty 0 actualResult

      it "Min 2x₁ with mixed constraints: obj=0, x₂=10" $ do
        let obj = Min (M.fromList [(1, 2)])
            constraints =
              [ LEQ (M.fromList [(1, 2)]) 20
              , GEQ (M.fromList [(2, 1)]) 10
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 10)]) 0 actualResult

    describe "Infeasibility tests" $ do
      it "Conflicting bounds x₁ <= 15 and x₁ >= 15.01: infeasible" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 15
              , GEQ (M.fromList [(1, 1)]) 15.01
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

      it "Conflicting bounds with additional constraint: infeasible" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 15
              , GEQ (M.fromList [(1, 1)]) 15.01
              , GEQ (M.fromList [(2, 1)]) 10
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

      it "Min x₁ with duplicate GEQ constraints: obj=0, x₂=1" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 1), (2, 1)]) 1
              , GEQ (M.fromList [(1, 1), (2, 1)]) 1
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 1 % 1)]) 0 actualResult

      it "Conflicting x₁+x₂ >= 2 and x₁+x₂ <= 1: infeasible" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 1), (2, 1)]) 2
              , LEQ (M.fromList [(1, 1), (2, 1)]) 1
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

    describe "LEQ/GEQ reduction bug tests" $ do
      it "testLeqGeqBugMin1: obj=3, x₁=3, x₂=3" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 1)]) 3
              , LEQ (M.fromList [(1, 1)]) 3
              , GEQ (M.fromList [(2, 1)]) 3
              , LEQ (M.fromList [(2, 1)]) 3
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 3), (2, 3)]) 3 actualResult

      it "testLeqGeqBugMax1: obj=3, x₁=3, x₂=3" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 1)]) 3
              , LEQ (M.fromList [(1, 1)]) 3
              , GEQ (M.fromList [(2, 1)]) 3
              , LEQ (M.fromList [(2, 1)]) 3
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 3), (2, 3)]) 3 actualResult

      it "testLeqGeqBugMin2: obj=3, x₁=3, x₂=3" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 1)]) 3
              , LEQ (M.fromList [(1, 1)]) 3
              , GEQ (M.fromList [(2, 1)]) 3
              , LEQ (M.fromList [(2, 1)]) 3
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 3), (2, 3)]) 3 actualResult

      it "testLeqGeqBugMax2: obj=3, x₁=3, x₂=3" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 1)]) 3
              , LEQ (M.fromList [(1, 1)]) 3
              , GEQ (M.fromList [(2, 1)]) 3
              , LEQ (M.fromList [(2, 1)]) 3
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 3), (2, 3)]) 3 actualResult

    -- PolyPaver-style tests with shared parameters
    describe "PolyPaver-style tests (feasible region [0,2.5]²)" $ do
      let x1l = 0.0
          x1r = 2.5
          x2l = 0.0
          x2r = 2.5
          dx1l = -1
          dx1r = -0.9
          dx2l = -0.9
          dx2r = -0.8
          yl = 4
          yr = 5
          mkConstraints obj =
            ( obj
            ,
              [ LEQ (M.fromList [(1, dx1l), (2, dx2l), (3, (-1))]) (-yl + dx1l * x1l + dx2l * x2l)
              , GEQ (M.fromList [(1, dx1r), (2, dx2r), (3, (-1))]) (-yr + dx1r * x1l + dx2r * x2l)
              , GEQ (M.fromList [(1, 1)]) x1l
              , LEQ (M.fromList [(1, 1)]) x1r
              , GEQ (M.fromList [(2, 1)]) x2l
              , LEQ (M.fromList [(2, 1)]) x2r
              , LEQ (M.fromList [(3, 1)]) 0
              ]
            )

      it "Min x₁: x₁=7/4, x₂=5/2" $ do
        let (obj, constraints) = mkConstraints (Min (M.fromList [(1, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 7 % 4), (2, 5 % 2), (3, 0)]) (7 % 4) actualResult

      it "Max x₁: x₁=5/2, x₂=5/3" $ do
        let (obj, constraints) = mkConstraints (Max (M.fromList [(1, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          -- A zero variable may be non-basic and omitted from the result.
          M.union varMap (M.singleton 3 0) `shouldBe` M.fromList [(1, 5 % 2), (2, 5 % 3), (3, 0)]
          computeObjective obj varMap `shouldBe` (5 % 2)

      it "Min x₂: x₂=5/3" $ do
        let (obj, constraints) = mkConstraints (Min (M.fromList [(2, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 5 % 3), (1, 5 % 2), (3, 0)]) (5 % 3) actualResult

      it "Max x₂: x₂=5/2" $ do
        let (obj, constraints) = mkConstraints (Max (M.fromList [(2, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.union varMap (M.singleton 3 0) `shouldBe` M.fromList [(2, 5 % 2), (1, 5 % 2), (3, 0)]
          computeObjective obj varMap `shouldBe` (5 % 2)

    describe "PolyPaver-style tests (infeasible region [0,1.5]²)" $ do
      let x1l = 0.0
          x1r = 1.5
          x2l = 0.0
          x2r = 1.5
          dx1l = -1
          dx1r = -0.9
          dx2l = -0.9
          dx2r = -0.8
          yl = 4
          yr = 5
          mkConstraints obj =
            ( obj
            ,
              [ LEQ (M.fromList [(1, dx1l), (2, dx2l), (3, (-1))]) (-yl + dx1l * x1l + dx2l * x2l)
              , GEQ (M.fromList [(1, dx1r), (2, dx2r), (3, (-1))]) (-yr + dx1r * x1l + dx2r * x2l)
              , GEQ (M.fromList [(1, 1)]) x1l
              , LEQ (M.fromList [(1, 1)]) x1r
              , GEQ (M.fromList [(2, 1)]) x2l
              , LEQ (M.fromList [(2, 1)]) x2r
              , LEQ (M.fromList [(3, 1)]) 0
              ]
            )

      it "Max x₁: infeasible" $ do
        let (obj, constraints) = mkConstraints (Max (M.fromList [(1, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

      it "Min x₁: infeasible" $ do
        let (obj, constraints) = mkConstraints (Min (M.fromList [(1, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

      it "Max x₂: infeasible" $ do
        let (obj, constraints) = mkConstraints (Max (M.fromList [(2, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

      it "Min x₂: infeasible" $ do
        let (obj, constraints) = mkConstraints (Min (M.fromList [(2, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

    describe "PolyPaver-style tests (feasible region [0,3.5]²)" $ do
      let x1l = 0.0
          x1r = 3.5
          x2l = 0.0
          x2r = 3.5
          dx1l = -1
          dx1r = -0.9
          dx2l = -0.9
          dx2r = -0.8
          yl = 4
          yr = 5
          mkConstraints obj =
            ( obj
            ,
              [ LEQ (M.fromList [(1, dx1l), (2, dx2l), (3, (-1))]) (-yl + dx1l * x1l + dx2l * x2l)
              , GEQ (M.fromList [(1, dx1r), (2, dx2r), (3, (-1))]) (-yr + dx1r * x1l + dx2r * x2l)
              , GEQ (M.fromList [(1, 1)]) x1l
              , LEQ (M.fromList [(1, 1)]) x1r
              , GEQ (M.fromList [(2, 1)]) x2l
              , LEQ (M.fromList [(2, 1)]) x2r
              , LEQ (M.fromList [(3, 1)]) 0
              ]
            )

      it "Max x₁: x₁=7/2" $ do
        let (obj, constraints) = mkConstraints (Max (M.fromList [(1, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.union varMap (M.singleton 3 0) `shouldBe` M.fromList [(2, 5 % 9), (1, 7 % 2), (3, 0)]
          computeObjective obj varMap `shouldBe` (7 % 2)

      it "Min x₁: x₁=17/20" $ do
        let (obj, constraints) = mkConstraints (Min (M.fromList [(1, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 17 % 20), (2, 7 % 2), (3, 0)]) (17 % 20) actualResult

      it "Max x₂: x₂=7/2" $ do
        let (obj, constraints) = mkConstraints (Max (M.fromList [(2, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 7 % 2), (1, 22 % 9)]) (7 % 2) actualResult

      it "Min x₂: x₂=5/9" $ do
        let (obj, constraints) = mkConstraints (Min (M.fromList [(2, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 5 % 9), (1, 7 % 2), (3, 0)]) (5 % 9) actualResult

    describe "PolyPaver two-function tests (infeasible)" $ do
      let x1l = 0.0
          x1r = 2.5
          x2l = 0.0
          x2r = 2.5
          f1dx1l = -1
          f1dx1r = -0.9
          f1dx2l = -0.9
          f1dx2r = -0.8
          f1yl = 4
          f1yr = 5
          f2dx1l = -1
          f2dx1r = -0.9
          f2dx2l = -0.9
          f2dx2r = -0.8
          f2yl = 1
          f2yr = 2
          mkConstraints obj =
            ( obj
            ,
              [ LEQ (M.fromList [(1, f1dx1l), (2, f1dx2l), (3, (-1))]) (-f1yl + f1dx1l * x1l + f1dx2l * x2l)
              , GEQ (M.fromList [(1, f1dx1r), (2, f1dx2r), (3, (-1))]) (-f1yr + f1dx1r * x1l + f1dx2r * x2l)
              , LEQ (M.fromList [(1, f2dx1l), (2, f2dx2l), (4, (-1))]) (-f2yl + f2dx1l * x1l + f2dx2l * x2l)
              , GEQ (M.fromList [(1, f2dx1r), (2, f2dx2r), (4, (-1))]) (-f2yr + f2dx1r * x1l + f2dx2r * x2l)
              , GEQ (M.fromList [(1, 1)]) x1l
              , LEQ (M.fromList [(1, 1)]) x1r
              , GEQ (M.fromList [(2, 1)]) x2l
              , LEQ (M.fromList [(2, 1)]) x2r
              , LEQ (M.fromList [(3, 1)]) 0
              , LEQ (M.fromList [(4, 1)]) 0
              ]
            )

      it "Max x₁: infeasible" $ do
        let (obj, constraints) = mkConstraints (Max (M.fromList [(1, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

      it "Min x₁: infeasible" $ do
        let (obj, constraints) = mkConstraints (Min (M.fromList [(1, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

      it "Max x₂: infeasible" $ do
        let (obj, constraints) = mkConstraints (Max (M.fromList [(2, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

      it "Min x₂: infeasible" $ do
        let (obj, constraints) = mkConstraints (Min (M.fromList [(2, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectInfeasible actualResult

    describe "PolyPaver two-function tests (feasible)" $ do
      let x1l = 0.0
          x1r = 2.5
          x2l = 0.0
          x2r = 2.5
          f1dx1l = -1
          f1dx1r = -0.9
          f1dx2l = -0.9
          f1dx2r = -0.8
          f1yl = 4
          f1yr = 5
          f2dx1l = -0.66
          f2dx1r = -0.66
          f2dx2l = -0.66
          f2dx2r = -0.66
          f2yl = 3
          f2yr = 4
          mkConstraints obj =
            ( obj
            ,
              [ LEQ (M.fromList [(1, f1dx1l), (2, f1dx2l), (3, (-1))]) (-f1yl + f1dx1l * x1l + f1dx2l * x2l)
              , GEQ (M.fromList [(1, f1dx1r), (2, f1dx2r), (3, (-1))]) (-f1yr + f1dx1r * x1l + f1dx2r * x2l)
              , LEQ (M.fromList [(1, f2dx1l), (2, f2dx2l), (4, (-1))]) (-f2yl + f2dx1l * x1l + f2dx2l * x2l)
              , GEQ (M.fromList [(1, f2dx1r), (2, f2dx2r), (4, (-1))]) (-f2yr + f2dx1r * x1l + f2dx2r * x2l)
              , GEQ (M.fromList [(1, 1)]) x1l
              , LEQ (M.fromList [(1, 1)]) x1r
              , GEQ (M.fromList [(2, 1)]) x2l
              , LEQ (M.fromList [(2, 1)]) x2r
              , LEQ (M.fromList [(3, 1)]) 0
              , LEQ (M.fromList [(4, 1)]) 0
              ]
            )

      it "Max x₁: x₁=5/2" $ do
        let (obj, constraints) = mkConstraints (Max (M.fromList [(1, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 5 % 2), (2, 45 % 22), (4, 0)]) (5 % 2) actualResult

      it "Min x₁: x₁=45/22" $ do
        let (obj, constraints) = mkConstraints (Min (M.fromList [(1, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 45 % 22), (2, 5 % 2), (4, 0)]) (45 % 22) actualResult

      it "Max x₂: x₂=5/2" $ do
        let (obj, constraints) = mkConstraints (Max (M.fromList [(2, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 5 % 2), (1, 5 % 2), (4, 0)]) (5 % 2) actualResult

      it "Min x₂: x₂=45/22" $ do
        let (obj, constraints) = mkConstraints (Min (M.fromList [(2, 1)]))
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 45 % 22), (1, 5 % 2), (4, 0)]) (45 % 22) actualResult

    describe "QuickCheck-generated regression tests" $ do
      it "testQuickCheck1: obj=-370, x₁=5/3, x₂=26" $ do
        let obj = Max (M.fromList [(1, 12), (2, -15)])
            constraints =
              [ EQ (M.fromList [(1, 24), (2, -2)]) (-12)
              , GEQ (M.fromList [(1, -20), (2, 11)]) (-7)
              , GEQ (M.fromList [(1, -28), (2, 5)]) (-8)
              , GEQ (M.fromList [(1, 3), (2, 0)]) 5
              , LEQ (M.fromList [(1, -48)]) (-1)
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 26), (1, 5 % 3)]) (-370) actualResult

      it "testQuickCheck2: obj=-2/9, x₁=14/9, x₂=8/9" $ do
        let obj = Max (M.fromList [(1, -3), (2, 5)])
            constraints =
              [ LEQ (M.fromList [(1, -6), (2, 6)]) 4
              , LEQ (M.fromList [(1, 1), (2, -4), (3, 3)]) (-2)
              , LEQ (M.fromList [(2, 7), (1, -4)]) 0
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(1, 14 % 9), (2, 8 % 9)]) ((-2) % 9) actualResult

      it "testQuickCheck3 (tests objective simplification): obj=-8, x₂=2" $ do
        let obj = Min (M.fromList [(2, 0), (2, -4)])
            constraints =
              [ GEQ (M.fromList [(1, 5), (2, 4)]) (-4)
              , LEQ (M.fromList [(1, -1), (2, -1)]) 2
              , LEQ (M.fromList [(2, 1)]) 2
              , GEQ (M.fromList [(1, -5), (2, -1), (2, 1)]) (-5)
              ]
        actualResult <- solveNonNeg [obj] constraints
        expectOptimal obj (M.fromList [(2, 2)]) (-8) actualResult

  describe "zero objectives after phase one" $ do
    mapM_
      ( \obj ->
          it ("optimizes " ++ show obj ++ " after introducing artificial variables") $ do
            let domains = VarDomainMap $ M.singleton 1 nonNegative
            result <- runNoLoggingT $ twoPhaseSimplex domains [obj] [GEQ (M.singleton 1 1) 1]
            result.feasibleSystem `shouldSatisfy` isJust
            case result.objectiveResults of
              [ObjectiveResult _ (Optimal values)] -> do
                computeObjective obj values `shouldBe` 0
                M.findWithDefault 0 1 values `shouldSatisfy` (>= 1)
              _ -> expectationFailure $ "Unexpected result: " ++ show result
      )
      [Max M.empty, Min M.empty]

  describe "objective over a variable that is basic after phase one" $ do
    -- The equality makes x1 basic in the phase-one dict (x1 = 4 - x2) and the
    -- GEQ row needs an artificial too, so phase two has to back-substitute x1
    -- before pivoting: 2x1 + x2 becomes 8 - x2 with x2 >= 1.
    let constraints = [EQ (M.fromList [(1, 1), (2, 1)]) 4, GEQ (M.singleton 2 1) 1]
        obj = M.fromList [(1, 2), (2, 1)]
        cases =
          [ (Max obj, 7, (3, 1))
          , (Min obj, 4, (0, 4))
          ]
    mapM_
      ( \(objFunction, expected, (expectedX1, expectedX2)) ->
          it (show objFunction ++ ": obj=" ++ show expected) $ do
            mFeasibleSystem <- runNoLoggingT $ findFeasibleSolution constraints
            case mFeasibleSystem of
              Nothing -> expectationFailure "The feasible region contains (3, 1)"
              Just feasibleSystem -> do
                -- The premise of the test: x1 is basic after phase one.
                feasibleSystem.dict `shouldSatisfy` M.member 1
                outcome <- runNoLoggingT $ optimizeFeasibleSystem objFunction feasibleSystem
                case outcome of
                  Optimal values -> do
                    M.findWithDefault 0 1 values `shouldBe` expectedX1
                    M.findWithDefault 0 2 values `shouldBe` expectedX2
                    computeObjective objFunction values `shouldBe` expected
                  Unbounded -> expectationFailure "x2 >= 1 bounds the back-substituted objective"
      )
      cases

    it "adds a variable's own coefficient to the one it gets from the row of a basic variable" $ do
      -- The GEQ row makes x2 basic after phase one: x2 = 1 + x1 + s, where s >= 0 is
      -- its slack variable. So x1 - 2x2 is -2 - x1 - 2s, which is largest at x1 = 0
      -- and s = 0, where x2 = 1.
      let objFunction = Max (M.fromList [(1, 1), (2, -2)])
      mFeasibleSystem <-
        runNoLoggingT $ findFeasibleSolution [GEQ (M.fromList [(1, -1), (2, 1)]) 1, LEQ (M.singleton 1 1) 5]
      case mFeasibleSystem of
        Nothing -> expectationFailure "The feasible region contains (0, 1)"
        Just feasibleSystem -> do
          -- The premise of the test: x2 is basic after phase one, and x1 is not.
          M.member 2 feasibleSystem.dict `shouldBe` True
          M.member 1 feasibleSystem.dict `shouldBe` False
          outcome <- runNoLoggingT $ optimizeFeasibleSystem objFunction feasibleSystem
          case outcome of
            Optimal values -> do
              M.findWithDefault 0 1 values `shouldBe` 0
              M.findWithDefault 0 2 values `shouldBe` 1
              computeObjective objFunction values `shouldBe` (-2)
            Unbounded -> expectationFailure "The objective is at most -2"

  describe "optimizeFeasibleSystem's variable values" $ do
    -- The map holds variable values only. The solver's objective row, keyed by
    -- the objective variable's id, is not in it.
    let optimizeOver constraints objective = runNoLoggingT $ do
          mFeasibleSystem <- findFeasibleSolution constraints
          traverse (\feasible -> (,) feasible <$> optimizeFeasibleSystem objective feasible) mFeasibleSystem
        x1 = M.singleton 1 1

    it "leave out the objective row of a maximisation" $ do
      let objective = Max x1
      actual <- optimizeOver [LEQ x1 5] objective
      case actual of
        Just (feasible, Optimal values) -> do
          feasible.objectiveVar `shouldBe` 3
          values `shouldBe` M.fromList [(1, 5)]
          computeObjective objective values `shouldBe` 5
        _ -> expectationFailure $ "Expected the optimum x1 = 5, got " ++ show (snd <$> actual)

    it "leave out the objective row of a minimisation" $ do
      let objective = Min (M.singleton 1 (-1))
      actual <- optimizeOver [LEQ x1 5] objective
      case actual of
        Just (feasible, Optimal values) -> do
          feasible.objectiveVar `shouldBe` 3
          values `shouldBe` M.fromList [(1, 5)]
          computeObjective objective values `shouldBe` (-5)
        _ -> expectationFailure $ "Expected the optimum x1 = 5, got " ++ show (snd <$> actual)

    it "leave out the objective row when phase one needed an artificial variable" $ do
      let objective = Min x1
      actual <- optimizeOver [GEQ x1 1, LEQ x1 5] objective
      case actual of
        Just (feasible, Optimal values) -> do
          feasible.artificialVars `shouldBe` [4]
          feasible.objectiveVar `shouldBe` 5
          values `shouldBe` M.fromList [(1, 1)]
          computeObjective objective values `shouldBe` 1
        _ -> expectationFailure $ "Expected the optimum x1 = 1, got " ++ show (snd <$> actual)

  describe "constant constraints" $ do
    it "keeps the objective variable's id off a variable that only occurs in a constant constraint" $ do
      -- x7 only occurs in the tautology 0 * x7 <= 1, which phase one drops. The
      -- slack, artificial and objective variables still get ids above 7, so x7
      -- keeps its own value, 0, and is absent from the optimal point.
      let domainMap = VarDomainMap (M.fromList [(1, nonNegative), (7, nonNegative)])
          x1 = M.singleton 1 1
          objective = Max (M.singleton 1 (-1))
          constraints = [LEQ (M.singleton 7 0) 1, GEQ x1 1, LEQ x1 10, LEQ x1 11, LEQ x1 12]
      result <- solveWith domainMap [objective] constraints
      expectOptimal objective (M.fromList [(1, 1)]) (-1) result

    it "keeps the objective variable's id off the fresh variable of a shifted variable in a constant constraint" $ do
      -- x7 >= 3 is shifted onto the fresh x8, which like x7 only occurs in the
      -- dropped tautology. The slack, artificial and objective variables get ids
      -- above 8, so x8 is 0 and x7 is reported at its lower bound, 3.
      let domainMap = VarDomainMap (M.fromList [(1, nonNegative), (7, lowerBoundOnly 3)])
          x1 = M.singleton 1 1
          objective = Max (M.singleton 1 (-1))
          constraints = [LEQ (M.singleton 7 0) 1, GEQ x1 1, LEQ x1 10, LEQ x1 11, LEQ x1 12, LEQ x1 13]
      result <- solveWith domainMap [objective] constraints
      expectOptimal objective (M.fromList [(1, 1), (7, 3)]) (-1) result

    it "allocates slack, artificial and objective ids above a variable that only occurs in a constant constraint" $ do
      let x1 = M.singleton 1 1
          constraints = [LEQ (M.singleton 7 0) 1, GEQ x1 1, LEQ x1 10, LEQ x1 11, LEQ x1 12]
      mFeasibleSystem <- runNoLoggingT $ findFeasibleSolution constraints
      case mFeasibleSystem of
        Just feasible -> do
          feasible.slackVars `shouldSatisfy` (\vars -> not (null vars) && all (> 7) vars)
          feasible.artificialVars `shouldSatisfy` (\vars -> not (null vars) && all (> 7) vars)
          feasible.objectiveVar `shouldSatisfy` (> 7)
        Nothing -> expectationFailure "x₁ = 1 satisfies every constraint"

    describe "accepts constant tautologies" $ do
      mapM_
        ( \constraint ->
            it (show constraint ++ " is feasible") $ do
              result <- runNoLoggingT $ twoPhaseSimplex (VarDomainMap M.empty) [] [constraint]
              result.feasibleSystem `shouldSatisfy` isJust
        )
        [LEQ M.empty 1, LEQ M.empty 0, GEQ M.empty (-1), GEQ M.empty 0, EQ M.empty 0]

    describe "rejects constant contradictions" $ do
      mapM_
        ( \constraint ->
            it (show constraint ++ " is infeasible") $ do
              result <- runNoLoggingT $ twoPhaseSimplex (VarDomainMap M.empty) [] [constraint]
              (result.feasibleSystem, result.objectiveResults) `shouldBe` (Nothing, [])
        )
        [LEQ M.empty (-1), GEQ M.empty 1, EQ M.empty 1, EQ M.empty (-1)]

    it "optimises variable constraints alongside constant tautologies" $ do
      let tautologies =
            [LEQ M.empty 1, LEQ M.empty 0, GEQ M.empty (-1), GEQ M.empty 0, EQ M.empty 0]
          obj = Max (M.singleton 1 1)
          domainMap = VarDomainMap $ M.singleton 1 (boundedRange 0 3)
          constraints = LEQ (M.singleton 1 1) 2 : tautologies
      result <- runNoLoggingT $ twoPhaseSimplex domainMap [obj] constraints
      result.feasibleSystem `shouldSatisfy` isJust
      case result.objectiveResults of
        [ObjectiveResult _ (Optimal varMap)] -> do
          M.findWithDefault 0 1 varMap `shouldBe` 2
          computeObjective obj varMap `shouldBe` 2
        _ -> expectationFailure $ "Unexpected result: " ++ show result

    it "treats an explicit zero coefficient as a constant constraint" $ do
      let domainMap = VarDomainMap $ M.singleton 1 nonNegative
      result <- runNoLoggingT $ twoPhaseSimplex domainMap [] [LEQ (M.singleton 1 0) (-1)]
      (result.feasibleSystem, result.objectiveResults) `shouldBe` (Nothing, [])

    it "finds a feasible system for a single constant tautology without throwing" $ do
      actual <- runNoLoggingT $ findFeasibleSolution [LEQ M.empty 1]
      case actual of
        Just feasible -> do
          feasible.dict `shouldBe` M.empty
          feasible.slackVars `shouldBe` []
          feasible.artificialVars `shouldBe` []
          feasible.objectiveVar `shouldBe` 1
        Nothing -> expectationFailure "0 <= 1 holds for every variable assignment"

  describe "twoPhaseSimplex with empty constraint system" $ do
    describe "Single variable with boundedRange" $ do
      it "Max x₁ with 0 ≤ x₁ ≤ 10: optimal at x₁=10" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 0 10)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.findWithDefault 0 1 varMap `shouldBe` 10
          computeObjective obj varMap `shouldBe` 10

      it "Min x₁ with 0 ≤ x₁ ≤ 10: optimal at x₁=0" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 0 10)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.findWithDefault 0 1 varMap `shouldBe` 0
          computeObjective obj varMap `shouldBe` 0

      it "Max x₁ with 5 ≤ x₁ ≤ 15: optimal at x₁=15" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 5 15)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.findWithDefault 0 1 varMap `shouldBe` 15
          computeObjective obj varMap `shouldBe` 15

      it "Min x₁ with 5 ≤ x₁ ≤ 15: optimal at x₁=5" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 5 15)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.findWithDefault 0 1 varMap `shouldBe` 5
          computeObjective obj varMap `shouldBe` 5

      it "Max x₁ with -5 ≤ x₁ ≤ 10: optimal at x₁=10" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange (-5) 10)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.findWithDefault 0 1 varMap `shouldBe` 10
          computeObjective obj varMap `shouldBe` 10

      it "Min x₁ with -5 ≤ x₁ ≤ 10: optimal at x₁=-5" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange (-5) 10)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.findWithDefault 0 1 varMap `shouldBe` (-5)
          computeObjective obj varMap `shouldBe` (-5)

    describe "Two variables with boundedRange" $ do
      it "Max x₁ + x₂ with 0 ≤ x₁ ≤ 10, 0 ≤ x₂ ≤ 10: optimal at 20" $ do
        let obj = Max (M.fromList [(1, 1), (2, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 0 10), (2, boundedRange 0 10)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.lookup 1 varMap `shouldBe` Just 10
          M.lookup 2 varMap `shouldBe` Just 10
          computeObjective obj varMap `shouldBe` 20

      it "Min x₁ + x₂ with 0 ≤ x₁ ≤ 10, 0 ≤ x₂ ≤ 10: optimal at 0" $ do
        let obj = Min (M.fromList [(1, 1), (2, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 0 10), (2, boundedRange 0 10)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          computeObjective obj varMap `shouldBe` 0

      it "Max 2x₁ - x₂ with 0 ≤ x₁ ≤ 10, 0 ≤ x₂ ≤ 5: optimal at 20" $ do
        let obj = Max (M.fromList [(1, 2), (2, -1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 0 10), (2, boundedRange 0 5)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.lookup 1 varMap `shouldBe` Just 10
          M.findWithDefault 0 2 varMap `shouldBe` 0
          computeObjective obj varMap `shouldBe` 20

    describe "NonNegative only (no upper bound), empty constraints" $ do
      it "Max x₁ with x₁ ≥ 0 and no constraints: unbounded" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, nonNegative)]
        actualResult <- solveWith domainMap [obj] constraints
        expectUnbounded actualResult

      it "Min x₁ with x₁ ≥ 0 and no constraints: optimal at 0" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, nonNegative)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.findWithDefault 0 1 varMap `shouldBe` 0

  describe "twoPhaseSimplex (with VarDomainMap)" $ do
    it "Shift transformation with negative lower bound" $ do
      let obj = Max (M.fromList [(1, 1)])
          constraints = [LEQ (M.fromList [(1, 1)]) 10]
          domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5))]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 10

    it "Shift transformation finds minimum at negative bound" $ do
      let obj = Min (M.fromList [(1, 1)])
          constraints = [LEQ (M.fromList [(1, 1)]) 0]
          domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5))]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just (-5)

    it "keeps Shift fresh variables distinct from existing non-negative variables" $ do
      let obj = Max (M.fromList [(2, 1)])
          constraints = [LEQ (M.fromList [(1, 1), (2, 1)]) 5]
          domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-1)), (2, nonNegative)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimal obj (M.fromList [(1, -1), (2, 6)]) 6 actualResult

    it "Split transformation for unbounded variable (max)" $ do
      let obj = Max (M.fromList [(1, 1)])
          constraints =
            [ LEQ (M.fromList [(1, 1)]) 10
            , GEQ (M.fromList [(1, 1)]) (-10)
            ]
          domainMap = VarDomainMap $ M.fromList [(1, unbounded)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 10

    it "Split transformation for unbounded variable (min)" $ do
      let obj = Min (M.fromList [(1, 1)])
          constraints =
            [ LEQ (M.fromList [(1, 1)]) 10
            , GEQ (M.fromList [(1, 1)]) (-10)
            ]
          domainMap = VarDomainMap $ M.fromList [(1, unbounded)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just (-10)

    it "Shift with positive lower bound" $ do
      let obj = Max (M.fromList [(1, 1)])
          constraints = [LEQ (M.fromList [(1, 1)]) 10]
          domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly 5)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 10

    it "Shift finds minimum at positive bound" $ do
      let obj = Min (M.fromList [(1, 1)])
          constraints = [LEQ (M.fromList [(1, 1)]) 10]
          domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly 5)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 5

    it "Mixed domain types" $ do
      let obj = Max (M.fromList [(1, 1), (2, 1)])
          constraints =
            [ LEQ (M.fromList [(1, 1), (2, 1)]) 5
            , GEQ (M.fromList [(2, 1)]) (-3)
            ]
          domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-2)), (2, unbounded)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        let xVal = M.findWithDefault 0 1 varMap
            yVal = M.findWithDefault 0 2 varMap
            oVal = computeObjective obj varMap
        (xVal + yVal) `shouldBe` 5
        oVal `shouldBe` 5

    it "lowerBoundOnly 0 is equivalent to NonNegative" $ do
      let obj = Max (M.fromList [(1, 3), (2, 5)])
          constraints =
            [ LEQ (M.fromList [(1, 3), (2, 1)]) 15
            , LEQ (M.fromList [(1, 1), (2, 1)]) 7
            , LEQ (M.fromList [(2, 1)]) 4
            , LEQ (M.fromList [(1, -1), (2, 2)]) 6
            ]
          domainMap1 = VarDomainMap $ M.fromList [(1, lowerBoundOnly 0), (2, lowerBoundOnly 0)]
          domainMap2 = VarDomainMap $ M.fromList [(1, nonNegative), (2, nonNegative)]
      actualResult1 <- solveWith domainMap1 [obj] constraints
      actualResult2 <- solveWith domainMap2 [obj] constraints
      -- Both should produce the same optimal solution with x₁=3, x₂=4
      case (actualResult1, actualResult2) of
        ( SimplexResult (Just _) [ObjectiveResult _ (Optimal varMap1)] _ _
          , SimplexResult (Just _) [ObjectiveResult _ (Optimal varMap2)] _ _
          ) -> do
            varMap1 `shouldBe` M.fromList [(1, 3), (2, 4)]
            varMap1 `shouldBe` varMap2
        _ -> expectationFailure "Expected optimal results"

    it "Infeasible system with domain constraint" $ do
      let obj = Max (M.fromList [(1, 1)])
          constraints = [LEQ (M.fromList [(1, 1)]) 5]
          domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly 10)]
      actualResult <- solveWith domainMap [obj] constraints
      expectInfeasible actualResult

  describe "twoPhaseSimplex with upper bounds (AddUpperBound transformation)" $ do
    describe "Simple single variable systems" $ do
      it "Max x₁ with x₁ ≥ 0, x₁ ≤ 5 (using boundedRange): optimal at x₁=5" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 0 5)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 5

      it "Min x₁ with x₁ ≥ 0, x₁ ≤ 10 (using boundedRange): optimal at x₁=0" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 0 10)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          -- Note: non-basic variables with value 0 may not appear in varValMap
          M.findWithDefault 0 1 varMap `shouldBe` 0

      it "Max x₁ with -5 ≤ x₁ ≤ 10 (bounded range with negative lower): optimal at x₁=10" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange (-5) 10)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 10

      it "Min x₁ with -5 ≤ x₁ ≤ 10 (bounded range with negative lower): optimal at x₁=-5" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange (-5) 10)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just (-5)

      it "Infeasible: lower bound > upper bound" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 10 5)]
        actualResult <- solveWith domainMap [obj] constraints
        expectInfeasible actualResult

    describe "Two variable systems with upper bounds" $ do
      it "Max x₁ + x₂ with 0 ≤ x₁ ≤ 3, 0 ≤ x₂ ≤ 4: optimal at x₁=3, x₂=4" $ do
        let obj = Max (M.fromList [(1, 1), (2, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 0 3), (2, boundedRange 0 4)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.lookup 1 varMap `shouldBe` Just 3
          M.lookup 2 varMap `shouldBe` Just 4
          computeObjective obj varMap `shouldBe` 7

      it "Max 2x₁ - x₂ with -2 ≤ x₁ ≤ 5, -3 ≤ x₂ ≤ 4" $ do
        -- Maximize 2x₁ - x₂: want x₁ = 5 (max), x₂ = -3 (min)
        -- Optimal: 2*5 - (-3) = 13
        let obj = Max (M.fromList [(1, 2), (2, -1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange (-2) 5), (2, boundedRange (-3) 4)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.lookup 1 varMap `shouldBe` Just 5
          M.lookup 2 varMap `shouldBe` Just (-3)
          computeObjective obj varMap `shouldBe` 13

      it "Mixed bounds: x₁ nonNegative, x₂ with upper bound only (unbounded below)" $ do
        -- x₁ ≥ 0, x₂ ≤ 10 (no lower bound)
        -- Max x₁ + x₂ with x₁ + x₂ ≤ 20
        let obj = Max (M.fromList [(1, 1), (2, 1)])
            constraints = [LEQ (M.fromList [(1, 1), (2, 1)]) 20]
            domainMap = VarDomainMap $ M.fromList [(1, nonNegative), (2, upperBoundOnly 10)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let x1 = M.findWithDefault 0 1 varMap
              x2 = M.findWithDefault 0 2 varMap
          x1 `shouldSatisfy` (>= 0)
          x2 `shouldSatisfy` (<= 10)
          (x1 + x2) `shouldBe` 20

  describe "twoPhaseSimplex with fixed variables (Fix transformation)" $ do
    -- A variable whose lower and upper bound coincide is a constant. It is
    -- substituted out before phase one, so it needs no fresh variable and no
    -- bound row of its own.
    it "substitutes a fixed variable instead of adding a shift and a bound row" $ do
      let obj = Max (M.fromList [(1, 1)])
          constraints = [LEQ (M.fromList [(1, 1), (2, 1)]) 5]
          domainMap = VarDomainMap $ M.fromList [(1, boundedRange 0 10), (2, boundedRange 1 1)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimal obj (M.fromList [(1, 4), (2, 1)]) 4 actualResult
      case actualResult of
        SimplexResult (Just feasibleSystem) _ _ _ -> do
          -- x₂ = 1 leaves x₁ <= 4 and x₁ <= 10, both bounded rows with no
          -- artificial variable, and no row mentions the fixed variable.
          feasibleSystem.artificialVars `shouldBe` []
          mapM_ (\row -> row.varMapSum `shouldSatisfy` M.notMember 2) (M.elems feasibleSystem.dict)
        SimplexResult Nothing _ _ _ -> expectationFailure "Expected a feasible system"

    it "reports infeasibility when a fixed value contradicts a constraint" $ do
      -- x₂ = 7 but x₂ <= 5 leaves the constant contradiction 0 <= -2.
      let obj = Max (M.singleton 2 1)
          constraints = [LEQ (M.singleton 2 1) 5]
          domainMap = VarDomainMap $ M.singleton 2 (boundedRange 7 7)
      actualResult <- solveWith domainMap [obj] constraints
      (actualResult.feasibleSystem, actualResult.objectiveResults) `shouldBe` (Nothing, [])

    it "optimizes an objective that only mentions a fixed variable" $ do
      let obj = Max (M.singleton 2 1)
          domainMap = VarDomainMap $ M.singleton 2 (boundedRange 2 2)
      actualResult <- solveWith domainMap [obj] []
      expectOptimal obj (M.singleton 2 2) 2 actualResult

    it "keeps a fixed variable's value when the objective mixes it with a free variable" $ do
      -- Max 2x₁ + 3x₂ with x₂ = 2 and x₁ <= 1: the fixed term is a constant
      -- that leaves the optimum at x₁ = 1 while the objective value counts it.
      let obj = Max (M.fromList [(1, 2), (2, 3)])
          constraints = [LEQ (M.singleton 1 1) 1]
          domainMap = VarDomainMap $ M.fromList [(1, boundedRange 0 1), (2, boundedRange 2 2)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        computeObjective obj varMap `shouldBe` 8
        M.lookup 2 varMap `shouldBe` Just 2

  describe "twoPhaseSimplex with negative lower bounds (Shift transformation)" $ do
    describe "Simple single variable systems" $ do
      it "Max x₁ with x₁ ≤ 5, x₁ ≥ -3: optimal at upper bound x₁=5" $ do
        -- Simple case: maximize x with upper bound 5 and lower bound -3
        -- Optimal should be at x₁ = 5
        let obj = Max (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(1, 1)]) 5]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-3))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 5

      it "Min x₁ with x₁ ≤ 5, x₁ ≥ -3: optimal at lower bound x₁=-3" $ do
        -- Minimize x with upper bound 5 and lower bound -3
        -- Optimal should be at x₁ = -3
        let obj = Min (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(1, 1)]) 5]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-3))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just (-3)

      it "Max x₁ with x₁ ≥ -10, x₁ ≤ -2: optimal at x₁=-2" $ do
        -- Both bounds are negative, maximize
        let obj = Max (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(1, 1)]) (-2)]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-10))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just (-2)

      it "Min x₁ with x₁ ≥ -10, x₁ ≤ -2: optimal at x₁=-10" $ do
        -- Both bounds are negative, minimize
        let obj = Min (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(1, 1)]) (-2)]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-10))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just (-10)

    describe "Two variable systems with negative bounds" $ do
      it "Max x₁ + x₂ with x₁ ≥ -2, x₂ ≥ -3, x₁ + x₂ ≤ 10" $ do
        -- Maximize sum, both can go up to contribute to sum ≤ 10
        -- With shifts: x₁' = x₁ + 2, x₂' = x₂ + 3
        -- Constraint becomes: x₁' + x₂' ≤ 15
        -- Optimal in transformed space: x₁' + x₂' = 15
        -- After unapply: x₁ + x₂ = 15 - 5 = 10
        let obj = Max (M.fromList [(1, 1), (2, 1)])
            constraints = [LEQ (M.fromList [(1, 1), (2, 1)]) 10]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-2)), (2, lowerBoundOnly (-3))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let x1 = M.findWithDefault 0 1 varMap
              x2 = M.findWithDefault 0 2 varMap
              objVal = computeObjective obj varMap
          -- Verify the actual objective value
          objVal `shouldBe` 10
          -- Verify lower bounds are respected
          x1 `shouldSatisfy` (>= (-2))
          x2 `shouldSatisfy` (>= (-3))

      it "Min x₁ + x₂ with x₁ ≥ -2, x₂ ≥ -3, x₁ + x₂ ≤ 10" $ do
        -- Minimize sum with lower bounds -2 and -3
        -- Optimal: x₁ = -2, x₂ = -3, sum = -5
        let obj = Min (M.fromList [(1, 1), (2, 1)])
            constraints = [LEQ (M.fromList [(1, 1), (2, 1)]) 10]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-2)), (2, lowerBoundOnly (-3))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let objVal = computeObjective obj varMap
          -- Verify the actual objective value
          objVal `shouldBe` (-5)
          M.lookup 1 varMap `shouldBe` Just (-2)
          M.lookup 2 varMap `shouldBe` Just (-3)

      it "Max 2x₁ - x₂ with x₁ ≥ -5, x₂ ≥ -4, x₁ ≤ 3, x₂ ≤ 6" $ do
        -- Maximize 2x₁ - x₂: want x₁ large (up to 3) and x₂ small (down to -4)
        -- Optimal: x₁ = 3, x₂ = -4, obj = 2*3 - (-4) = 10
        let obj = Max (M.fromList [(1, 2), (2, -1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 3
              , LEQ (M.fromList [(2, 1)]) 6
              ]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5)), (2, lowerBoundOnly (-4))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let x1 = M.findWithDefault 0 1 varMap
              x2 = M.findWithDefault 0 2 varMap
          M.lookup 1 varMap `shouldBe` Just 3
          M.lookup 2 varMap `shouldBe` Just (-4)
          -- Verify objective value computed from variables
          (2 * x1 - x2) `shouldBe` 10

      it "Min 2x₁ - x₂ with x₁ ≥ -5, x₂ ≥ -4, x₁ ≤ 3, x₂ ≤ 6" $ do
        -- Minimize 2x₁ - x₂: want x₁ small (down to -5) and x₂ large (up to 6)
        -- Optimal: x₁ = -5, x₂ = 6, obj = 2*(-5) - 6 = -16
        let obj = Min (M.fromList [(1, 2), (2, -1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 3
              , LEQ (M.fromList [(2, 1)]) 6
              ]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5)), (2, lowerBoundOnly (-4))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let x1 = M.findWithDefault 0 1 varMap
              x2 = M.findWithDefault 0 2 varMap
          M.lookup 1 varMap `shouldBe` Just (-5)
          M.lookup 2 varMap `shouldBe` Just 6
          -- Verify objective value computed from variables
          (2 * x1 - x2) `shouldBe` (-16)

    describe "Systems with GEQ constraints and negative bounds" $ do
      it "Max x₁ with x₁ ≥ -5, x₁ ≥ 2 (GEQ tightens bound)" $ do
        -- Lower bound is -5 but GEQ constraint says x₁ ≥ 2
        -- Without upper bound, this is unbounded for Max
        -- Add an upper bound via another constraint
        let obj = Max (M.fromList [(1, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 1)]) 2
              , LEQ (M.fromList [(1, 1)]) 10
              ]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 10

      it "Min x₁ with x₁ ≥ -5, x₁ ≥ 2 (GEQ tightens bound)" $ do
        -- Minimize with GEQ 2, so minimum is at x₁ = 2
        let obj = Min (M.fromList [(1, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 1)]) 2
              , LEQ (M.fromList [(1, 1)]) 10
              ]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 2

    describe "Systems with EQ constraints and negative bounds" $ do
      it "Max x₁ + x₂ with x₁ - x₂ = 0, x₁ ≥ -5, x₂ ≥ -5, x₁ ≤ 10" $ do
        -- x₁ = x₂, maximize x₁ + x₂ = 2x₁
        -- With x₁ ≤ 10, optimal is x₁ = x₂ = 10, obj = 20
        let obj = Max (M.fromList [(1, 1), (2, 1)])
            constraints =
              [ EQ (M.fromList [(1, 1), (2, -1)]) 0
              , LEQ (M.fromList [(1, 1)]) 10
              ]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5)), (2, lowerBoundOnly (-5))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let objVal = computeObjective obj varMap
          M.lookup 1 varMap `shouldBe` Just 10
          M.lookup 2 varMap `shouldBe` Just 10
          -- Verify objective value
          objVal `shouldBe` 20

      it "Min x₁ + x₂ with x₁ - x₂ = 0, x₁ ≥ -5, x₂ ≥ -5, x₁ ≤ 10" $ do
        -- x₁ = x₂, minimize x₁ + x₂ = 2x₁
        -- Lower bound is -5, so optimal is x₁ = x₂ = -5, obj = -10
        let obj = Min (M.fromList [(1, 1), (2, 1)])
            constraints =
              [ EQ (M.fromList [(1, 1), (2, -1)]) 0
              , LEQ (M.fromList [(1, 1)]) 10
              ]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5)), (2, lowerBoundOnly (-5))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let objVal = computeObjective obj varMap
          M.lookup 1 varMap `shouldBe` Just (-5)
          M.lookup 2 varMap `shouldBe` Just (-5)
          -- Verify objective value
          objVal `shouldBe` (-10)

    describe "Fractional negative bounds" $ do
      it "Max x₁ with x₁ ≥ -7/2, x₁ ≤ 5/2" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(1, 1)]) (5 % 2)]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly ((-7) % 2))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just (5 % 2)

      it "Min x₁ with x₁ ≥ -7/2, x₁ ≤ 5/2" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(1, 1)]) (5 % 2)]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly ((-7) % 2))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just ((-7) % 2)

  describe "twoPhaseSimplex with unbounded variables (Split transformation)" $ do
    describe "Simple single variable systems" $ do
      it "Max x₁ with -10 ≤ x₁ ≤ 10 (unbounded var with box constraints)" $ do
        -- x₁ is unbounded but constrained by -10 ≤ x₁ ≤ 10
        let obj = Max (M.fromList [(1, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 10
              , GEQ (M.fromList [(1, 1)]) (-10)
              ]
            domainMap = VarDomainMap $ M.fromList [(1, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 10

      it "Min x₁ with -10 ≤ x₁ ≤ 10 (unbounded var with box constraints)" $ do
        let obj = Min (M.fromList [(1, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 10
              , GEQ (M.fromList [(1, 1)]) (-10)
              ]
            domainMap = VarDomainMap $ M.fromList [(1, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just (-10)

      it "unbounded variable with only upper bound: Min finds negative value" $ do
        -- x₁ unbounded, only x₁ ≤ 5, minimize x₁
        -- This should be unbounded (no finite solution) since x₁ can go to -∞
        let obj = Min (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(1, 1)]) 5]
            domainMap = VarDomainMap $ M.fromList [(1, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        -- This should be unbounded (no finite optimum exists)
        expectUnbounded actualResult

      it "Min x₀ with x₀ ≥ -7 (variable id 0 is the only variable)" $ do
        -- 0 is the largest id of the system, so the fresh variables of its Split
        -- get ids 1 and 2.
        let obj = Min (M.fromList [(0, 1)])
            constraints = [GEQ (M.fromList [(0, 1)]) (-7)]
            domainMap = VarDomainMap $ M.fromList [(0, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimal obj (M.fromList [(0, -7)]) (-7) actualResult

      it "Max x₀ with 2x₀ ≤ 10, x₀ ≥ 0 (variable id 0 is the only variable)" $ do
        -- x₀ needs no fresh variable, so 0 is the largest id phase one sees and
        -- the slack variable gets id 1.
        let obj = Max (M.fromList [(0, 1)])
            constraints = [LEQ (M.fromList [(0, 2)]) 10]
            domainMap = VarDomainMap $ M.fromList [(0, nonNegative)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimal obj (M.fromList [(0, 5)]) 5 actualResult

    describe "Two variable systems with unbounded variables" $ do
      it "Max x₁ + x₂ with unbounded vars, -5 ≤ x₁ ≤ 5, -3 ≤ x₂ ≤ 7" $ do
        let obj = Max (M.fromList [(1, 1), (2, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 5
              , GEQ (M.fromList [(1, 1)]) (-5)
              , LEQ (M.fromList [(2, 1)]) 7
              , GEQ (M.fromList [(2, 1)]) (-3)
              ]
            domainMap = VarDomainMap $ M.fromList [(1, unbounded), (2, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.lookup 1 varMap `shouldBe` Just 5
          M.lookup 2 varMap `shouldBe` Just 7
          let objVal = computeObjective obj varMap
          objVal `shouldBe` 12

      it "Min x₁ + x₂ with unbounded vars, -5 ≤ x₁ ≤ 5, -3 ≤ x₂ ≤ 7" $ do
        let obj = Min (M.fromList [(1, 1), (2, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 5
              , GEQ (M.fromList [(1, 1)]) (-5)
              , LEQ (M.fromList [(2, 1)]) 7
              , GEQ (M.fromList [(2, 1)]) (-3)
              ]
            domainMap = VarDomainMap $ M.fromList [(1, unbounded), (2, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.lookup 1 varMap `shouldBe` Just (-5)
          M.lookup 2 varMap `shouldBe` Just (-3)
          let objVal = computeObjective obj varMap
          objVal `shouldBe` (-8)

      it "Max x₁ - x₂ with unbounded vars: x₁ up, x₂ down" $ do
        -- Maximize x₁ - x₂: want x₁ large (5) and x₂ small (-3)
        let obj = Max (M.fromList [(1, 1), (2, -1)])
            constraints =
              [ LEQ (M.fromList [(1, 1)]) 5
              , GEQ (M.fromList [(1, 1)]) (-5)
              , LEQ (M.fromList [(2, 1)]) 7
              , GEQ (M.fromList [(2, 1)]) (-3)
              ]
            domainMap = VarDomainMap $ M.fromList [(1, unbounded), (2, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.lookup 1 varMap `shouldBe` Just 5
          M.lookup 2 varMap `shouldBe` Just (-3)
          let objVal = computeObjective obj varMap
          objVal `shouldBe` 8

    describe "Systems with EQ constraints and unbounded variables" $ do
      it "Max x₁ with x₁ + x₂ = 10, unbounded vars, x₂ ≥ -5" $ do
        -- x₁ + x₂ = 10, x₂ ≥ -5, unbounded x₁
        -- Maximize x₁: make x₂ as small as possible (-5), so x₁ = 15
        let obj = Max (M.fromList [(1, 1)])
            constraints =
              [ EQ (M.fromList [(1, 1), (2, 1)]) 10
              , GEQ (M.fromList [(2, 1)]) (-5)
              ]
            domainMap = VarDomainMap $ M.fromList [(1, unbounded), (2, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.lookup 1 varMap `shouldBe` Just 15
          M.lookup 2 varMap `shouldBe` Just (-5)

      it "Min x₁ with x₁ + x₂ = 10, unbounded vars, x₂ ≤ 20" $ do
        -- x₁ + x₂ = 10, x₂ ≤ 20, unbounded x₁
        -- Minimize x₁: make x₂ as large as possible (20), so x₁ = -10
        let obj = Min (M.fromList [(1, 1)])
            constraints =
              [ EQ (M.fromList [(1, 1), (2, 1)]) 10
              , LEQ (M.fromList [(2, 1)]) 20
              ]
            domainMap = VarDomainMap $ M.fromList [(1, unbounded), (2, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          M.lookup 1 varMap `shouldBe` Just (-10)
          M.lookup 2 varMap `shouldBe` Just 20

  describe "twoPhaseSimplex with mixed domain types" $ do
    describe "NonNegative, negative lower bound, and unbounded in same system" $ do
      it "Max x₁ + x₂ + x₃ with x₁ ≥ 0, x₂ ≥ -5, x₃ unbounded, sum ≤ 20" $ do
        -- x₁ non-negative, x₂ has lower bound -5, x₃ unbounded
        -- All constrained by sum ≤ 20 and individual bounds
        let obj = Max (M.fromList [(1, 1), (2, 1), (3, 1)])
            constraints =
              [ LEQ (M.fromList [(1, 1), (2, 1), (3, 1)]) 20
              , LEQ (M.fromList [(1, 1)]) 10
              , LEQ (M.fromList [(2, 1)]) 8
              , LEQ (M.fromList [(3, 1)]) 15
              , GEQ (M.fromList [(3, 1)]) (-10)
              ]
            domainMap =
              VarDomainMap $
                M.fromList
                  [(1, nonNegative), (2, lowerBoundOnly (-5)), (3, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let objVal = computeObjective obj varMap
          -- Verify objective value
          objVal `shouldBe` 20

      it "Min x₁ + x₂ + x₃ with x₁ ≥ 0, x₂ ≥ -5, x₃ unbounded, sum ≥ -10" $ do
        -- Minimize sum with lower bound constraint
        let obj = Min (M.fromList [(1, 1), (2, 1), (3, 1)])
            constraints =
              [ GEQ (M.fromList [(1, 1), (2, 1), (3, 1)]) (-10)
              , LEQ (M.fromList [(1, 1)]) 10
              , LEQ (M.fromList [(2, 1)]) 8
              , LEQ (M.fromList [(3, 1)]) 15
              , GEQ (M.fromList [(3, 1)]) (-20)
              ]
            domainMap =
              VarDomainMap $
                M.fromList
                  [(1, nonNegative), (2, lowerBoundOnly (-5)), (3, unbounded)]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let x1 = M.findWithDefault 0 1 varMap
              x2 = M.findWithDefault 0 2 varMap
              x3 = M.findWithDefault 0 3 varMap
              objVal = computeObjective obj varMap
          -- Verify constraints
          x1 `shouldSatisfy` (>= 0)
          x2 `shouldSatisfy` (>= (-5))
          x3 `shouldSatisfy` (>= (-20))
          -- Verify objective value
          objVal `shouldBe` (-10)

    describe "Positive lower bound with other domain types" $ do
      it "Max 2x₁ + 3x₂ with x₁ ≥ 2 (positive bound), x₂ ≥ -3, 2x₁ + x₂ ≤ 20" $ do
        -- x₁ has positive lower bound (uses Shift)
        -- x₂ has negative lower bound (uses Shift)
        let obj = Max (M.fromList [(1, 2), (2, 3)])
            constraints =
              [ LEQ (M.fromList [(1, 2), (2, 1)]) 20
              , LEQ (M.fromList [(2, 1)]) 10
              ]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly 2), (2, lowerBoundOnly (-3))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let x1 = M.findWithDefault 0 1 varMap
              x2 = M.findWithDefault 0 2 varMap
          -- Verify constraints
          x1 `shouldSatisfy` (>= 2)
          x2 `shouldSatisfy` (>= (-3))
          (2 * x1 + x2) `shouldSatisfy` (<= 20)

      it "Min 2x₁ + 3x₂ with x₁ ≥ 2, x₂ ≥ -3, x₁ + x₂ ≥ 0" $ do
        -- Minimize with lower bounds
        -- x₁ = 2 (minimum), x₂ = -2 (to satisfy x₁ + x₂ ≥ 0)
        let obj = Min (M.fromList [(1, 2), (2, 3)])
            constraints =
              [ GEQ (M.fromList [(1, 1), (2, 1)]) 0
              , LEQ (M.fromList [(1, 1)]) 10
              , LEQ (M.fromList [(2, 1)]) 10
              ]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly 2), (2, lowerBoundOnly (-3))]
        actualResult <- solveWith domainMap [obj] constraints
        expectOptimalValues actualResult $ \varMap -> do
          let x1 = M.findWithDefault 0 1 varMap
              x2 = M.findWithDefault 0 2 varMap
          x1 `shouldSatisfy` (>= 2)
          x2 `shouldSatisfy` (>= (-3))
          (x1 + x2) `shouldSatisfy` (>= 0)

  describe "twoPhaseSimplex edge cases and infeasibility" $ do
    it "Infeasible: negative lower bound conflicts with GEQ constraint" $ do
      -- x₁ ≥ -5 (domain), but x₁ ≥ 10 and x₁ ≤ 5 (constraints conflict)
      let obj = Max (M.fromList [(1, 1)])
          constraints =
            [ GEQ (M.fromList [(1, 1)]) 10
            , LEQ (M.fromList [(1, 1)]) 5
            ]
          domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5))]
      actualResult <- solveWith domainMap [obj] constraints
      expectInfeasible actualResult

    it "Infeasible: unbounded variable with conflicting constraints" $ do
      let obj = Max (M.fromList [(1, 1)])
          constraints =
            [ GEQ (M.fromList [(1, 1)]) 10
            , LEQ (M.fromList [(1, 1)]) 5
            ]
          domainMap = VarDomainMap $ M.fromList [(1, unbounded)]
      actualResult <- solveWith domainMap [obj] constraints
      expectInfeasible actualResult

    it "Variable at exactly zero with negative lower bound" $ do
      -- x₁ ≥ -5, constraint x₁ = 0
      let obj = Max (M.fromList [(1, 1)])
          constraints = [EQ (M.fromList [(1, 1)]) 0]
          domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5))]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 0

    it "unbounded variable constrained to zero" $ do
      let obj = Max (M.fromList [(1, 1)])
          constraints = [EQ (M.fromList [(1, 1)]) 0]
          domainMap = VarDomainMap $ M.fromList [(1, unbounded)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> M.lookup 1 varMap `shouldBe` Just 0

    it "Multiple variables, only some with negative bounds" $ do
      -- x₁ ≥ 0 (non-negative), x₂ ≥ -10, x₃ ≥ 0
      -- Max x₁ + x₂ + x₃ with x₁ + x₂ + x₃ ≤ 15
      let obj = Max (M.fromList [(1, 1), (2, 1), (3, 1)])
          constraints = [LEQ (M.fromList [(1, 1), (2, 1), (3, 1)]) 15]
          domainMap =
            VarDomainMap $
              M.fromList
                [(1, nonNegative), (2, lowerBoundOnly (-10)), (3, nonNegative)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        let objVal = computeObjective obj varMap
        -- Verify objective value
        objVal `shouldBe` 15

  -- ===========================================================================
  -- Tests for internal preprocessing functions
  -- ===========================================================================

  describe "collectAllVars" $ do
    describe "Unit tests" $ do
      it "collects variables from Max objective" $ do
        let obj = Max (M.fromList [(1, 3), (2, 5)])
            constraints = []
        collectAllVars [obj] constraints `shouldBe` Set.fromList [1, 2]

      it "collects variables from Min objective" $ do
        let obj = Min (M.fromList [(3, 1), (4, -2)])
            constraints = []
        collectAllVars [obj] constraints `shouldBe` Set.fromList [3, 4]

      it "collects variables from LEQ constraint" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(2, 1), (3, 2)]) 10]
        collectAllVars [obj] constraints `shouldBe` Set.fromList [1, 2, 3]

      it "collects variables from GEQ constraint" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = [GEQ (M.fromList [(4, 1)]) 5]
        collectAllVars [obj] constraints `shouldBe` Set.fromList [1, 4]

      it "collects variables from EQ constraint" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = [EQ (M.fromList [(5, 2), (6, 3)]) 15]
        collectAllVars [obj] constraints `shouldBe` Set.fromList [1, 5, 6]

      it "collects variables from mixed constraints" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints =
              [ LEQ (M.fromList [(2, 1)]) 10
              , GEQ (M.fromList [(3, 1)]) 5
              , EQ (M.fromList [(4, 1)]) 7
              ]
        collectAllVars [obj] constraints `shouldBe` Set.fromList [1, 2, 3, 4]

      it "handles empty objective coefficients" $ do
        let obj = Max M.empty
            constraints = [LEQ (M.fromList [(1, 1)]) 10]
        collectAllVars [obj] constraints `shouldBe` Set.fromList [1]

      it "handles empty constraints" $ do
        let obj = Max (M.fromList [(1, 1), (2, 2)])
            constraints = []
        collectAllVars [obj] constraints `shouldBe` Set.fromList [1, 2]

      it "deduplicates variables appearing in multiple places" $ do
        let obj = Max (M.fromList [(1, 1), (2, 2)])
            constraints =
              [ LEQ (M.fromList [(1, 3), (3, 4)]) 10
              , GEQ (M.fromList [(2, 5), (3, 6)]) 5
              ]
        collectAllVars [obj] constraints `shouldBe` Set.fromList [1, 2, 3]

  describe "getTransform" $ do
    describe "Unit tests" $ do
      it "returns empty list for NonNegative domain" $ do
        getTransform 10 1 nonNegative `shouldBe` ([], 0)

      it "returns empty list for lowerBoundOnly 0" $ do
        getTransform 10 1 (lowerBoundOnly 0) `shouldBe` ([], 0)

      it "returns Shift for positive lower bound" $ do
        getTransform 10 1 (lowerBoundOnly 5) `shouldBe` ([Shift 1 10 5], 1)

      it "returns Shift for fractional positive lower bound" $ do
        getTransform 10 1 (lowerBoundOnly (3 % 2)) `shouldBe` ([Shift 1 10 (3 % 2)], 1)

      it "returns Shift for negative lower bound" $ do
        getTransform 10 1 (lowerBoundOnly (-5)) `shouldBe` ([Shift 1 10 (-5)], 1)

      it "returns Shift for fractional negative lower bound" $ do
        getTransform 10 1 (lowerBoundOnly ((-7) % 3)) `shouldBe` ([Shift 1 10 ((-7) % 3)], 1)

      it "returns Split for unbounded domain" $ do
        getTransform 10 1 unbounded `shouldBe` ([Split 1 10 11], 2)

      it "returns AddUpperBound for upper bound only" $ do
        getTransform 10 1 (upperBoundOnly 5) `shouldBe` ([Split 1 10 11, AddUpperBound 1 5], 2)

      it "returns Shift and AddUpperBound for bounded range" $ do
        getTransform 10 1 (boundedRange 2 10) `shouldBe` ([Shift 1 10 2, AddUpperBound 1 10], 1)

      it "returns Shift and AddUpperBound for negative lower bound with upper bound" $ do
        getTransform 10 1 (boundedRange (-5) 10) `shouldBe` ([Shift 1 10 (-5), AddUpperBound 1 10], 1)

      it "returns a single Fix for coincident bounds" $ do
        getTransform 10 1 (boundedRange 3 3) `shouldBe` ([Fix 1 3], 0)

      it "returns Fix rather than no transform for a variable fixed at zero" $ do
        getTransform 10 1 (boundedRange 0 0) `shouldBe` ([Fix 1 0], 0)

      it "returns Fix for a fractional coincident bound" $ do
        getTransform 10 1 (boundedRange (3 % 2) (3 % 2)) `shouldBe` ([Fix 1 (3 % 2)], 0)

      it "returns Fix for a negative coincident bound" $ do
        getTransform 10 1 (boundedRange (-5) (-5)) `shouldBe` ([Fix 1 (-5)], 0)

  describe "generateTransform" $ do
    describe "Unit tests" $ do
      it "generates no transform for NonNegative in domain map" $ do
        let domainMap = M.fromList [(1, nonNegative)]
        generateTransform domainMap 1 ([], 10) `shouldBe` ([], 10)

      it "generates Shift for positive bound in domain map" $ do
        let domainMap = M.fromList [(1, lowerBoundOnly 5)]
        generateTransform domainMap 1 ([], 10) `shouldBe` ([Shift 1 10 5], 11)

      it "generates Shift for negative bound and increments fresh var" $ do
        let domainMap = M.fromList [(1, lowerBoundOnly (-5))]
        generateTransform domainMap 1 ([], 10) `shouldBe` ([Shift 1 10 (-5)], 11)

      it "generates Split for unbounded and increments fresh var by 2" $ do
        let domainMap = M.fromList [(1, unbounded)]
        generateTransform domainMap 1 ([], 10) `shouldBe` ([Split 1 10 11], 12)

      it "treats variable not in domain map as unbounded" $ do
        let domainMap = M.empty
        generateTransform domainMap 1 ([], 10) `shouldBe` ([Split 1 10 11], 12)

      it "accumulates transforms" $ do
        let domainMap = M.fromList [(1, lowerBoundOnly 5)]
            existing = [AddUpperBound 2 3]
        generateTransform domainMap 1 (existing, 10) `shouldBe` ([Shift 1 10 5] ++ existing, 11)

      it "generates AddUpperBound for upper bound" $ do
        let domainMap = M.fromList [(1, boundedRange 0 10)]
        generateTransform domainMap 1 ([], 10) `shouldBe` ([AddUpperBound 1 10], 10)

      it "generates Fix for coincident bounds without consuming a fresh variable" $ do
        let domainMap = M.fromList [(1, boundedRange 3 3)]
        generateTransform domainMap 1 ([], 10) `shouldBe` ([Fix 1 3], 10)

  describe "applyShiftToObjective" $ do
    describe "Unit tests" $ do
      it "substitutes variable in Max objective" $ do
        let obj = Max (M.fromList [(1, 3), (2, 5)])
        applyShiftToObjective 1 10 (-5) obj `shouldBe` Max (M.fromList [(10, 3), (2, 5)])

      it "substitutes variable in Min objective" $ do
        let obj = Min (M.fromList [(1, -2), (2, 4)])
        applyShiftToObjective 1 10 (-3) obj `shouldBe` Min (M.fromList [(10, -2), (2, 4)])

      it "leaves objective unchanged if variable not present" $ do
        let obj = Max (M.fromList [(2, 5), (3, 7)])
        applyShiftToObjective 1 10 (-5) obj `shouldBe` Max (M.fromList [(2, 5), (3, 7)])

      it "preserves coefficient during substitution" $ do
        let obj = Max (M.fromList [(1, 100)])
        applyShiftToObjective 1 10 (-5) obj `shouldBe` Max (M.fromList [(10, 100)])

  describe "applyShiftToConstraint" $ do
    describe "Unit tests" $ do
      it "shifts LEQ constraint correctly" $ do
        -- x1 = x10 + (-5), so x1 has shift -5
        -- constraint: 2*x1 <= 10 becomes 2*x10 <= 10 - 2*(-5) = 20
        let constraint = LEQ (M.fromList [(1, 2)]) 10
        applyShiftToConstraint 1 10 (-5) constraint `shouldBe` LEQ (M.fromList [(10, 2)]) 20

      it "shifts GEQ constraint correctly" $ do
        let constraint = GEQ (M.fromList [(1, 3)]) 6
        applyShiftToConstraint 1 10 (-2) constraint `shouldBe` GEQ (M.fromList [(10, 3)]) 12

      it "shifts EQ constraint correctly" $ do
        let constraint = EQ (M.fromList [(1, 4)]) 8
        applyShiftToConstraint 1 10 (-1) constraint `shouldBe` EQ (M.fromList [(10, 4)]) 12

      it "leaves constraint unchanged if variable not present" $ do
        let constraint = LEQ (M.fromList [(2, 5)]) 10
        applyShiftToConstraint 1 10 (-5) constraint `shouldBe` LEQ (M.fromList [(2, 5)]) 10

      it "handles negative coefficients" $ do
        -- x1 = x10 + (-5), constraint: -3*x1 <= 10
        -- becomes -3*x10 <= 10 - (-3)*(-5) = 10 - 15 = -5
        let constraint = LEQ (M.fromList [(1, -3)]) 10
        applyShiftToConstraint 1 10 (-5) constraint `shouldBe` LEQ (M.fromList [(10, -3)]) (-5)

      it "handles multiple variables in constraint" $ do
        let constraint = LEQ (M.fromList [(1, 2), (2, 3)]) 10
        applyShiftToConstraint 1 10 (-5) constraint `shouldBe` LEQ (M.fromList [(10, 2), (2, 3)]) 20

  describe "applySplitToObjective" $ do
    describe "Unit tests" $ do
      it "splits variable in Max objective" $ do
        let obj = Max (M.fromList [(1, 3)])
        -- x1 = x10 - x11, so coeff 3 -> x10 gets 3, x11 gets -3
        applySplitToObjective 1 10 11 obj `shouldBe` Max (M.fromList [(10, 3), (11, -3)])

      it "splits variable in Min objective" $ do
        let obj = Min (M.fromList [(1, -2)])
        applySplitToObjective 1 10 11 obj `shouldBe` Min (M.fromList [(10, -2), (11, 2)])

      it "leaves objective unchanged if variable not present" $ do
        let obj = Max (M.fromList [(2, 5)])
        applySplitToObjective 1 10 11 obj `shouldBe` Max (M.fromList [(2, 5)])

      it "handles multiple variables" $ do
        let obj = Max (M.fromList [(1, 3), (2, 5)])
        applySplitToObjective 1 10 11 obj `shouldBe` Max (M.fromList [(10, 3), (11, -3), (2, 5)])

  describe "applySplitToConstraint" $ do
    describe "Unit tests" $ do
      it "splits variable in LEQ constraint" $ do
        let constraint = LEQ (M.fromList [(1, 2)]) 10
        applySplitToConstraint 1 10 11 constraint `shouldBe` LEQ (M.fromList [(10, 2), (11, -2)]) 10

      it "splits variable in GEQ constraint" $ do
        let constraint = GEQ (M.fromList [(1, 3)]) 5
        applySplitToConstraint 1 10 11 constraint `shouldBe` GEQ (M.fromList [(10, 3), (11, -3)]) 5

      it "splits variable in EQ constraint" $ do
        let constraint = EQ (M.fromList [(1, 4)]) 8
        applySplitToConstraint 1 10 11 constraint `shouldBe` EQ (M.fromList [(10, 4), (11, -4)]) 8

      it "leaves constraint unchanged if variable not present" $ do
        let constraint = LEQ (M.fromList [(2, 5)]) 10
        applySplitToConstraint 1 10 11 constraint `shouldBe` LEQ (M.fromList [(2, 5)]) 10

      it "handles negative coefficients" $ do
        let constraint = LEQ (M.fromList [(1, -3)]) 10
        applySplitToConstraint 1 10 11 constraint `shouldBe` LEQ (M.fromList [(10, -3), (11, 3)]) 10

      it "handles multiple variables" $ do
        let constraint = LEQ (M.fromList [(1, 2), (2, 3)]) 10
        applySplitToConstraint 1 10 11 constraint `shouldBe` LEQ (M.fromList [(10, 2), (11, -2), (2, 3)]) 10

  describe "shiftVarInMap" $ do
    it "leaves an empty map unchanged with no offset" $ do
      shiftVarInMap 1 10 (-5) M.empty `shouldBe` (M.empty, 0)

    it "leaves unrelated variables unchanged with no offset" $ do
      let coeffs = M.fromList [(2, 5), (3, -7)]
      shiftVarInMap 1 10 (-5) coeffs `shouldBe` (coeffs, 0)

    mapM_
      ( \(label, coeff, shift, offset) ->
          it ("substitutes a " ++ label ++ " coefficient and returns its exact offset") $ do
            let coeffs = M.fromList [(1, coeff), (2, 5), (3, -7)]
            shiftVarInMap 1 10 shift coeffs
              `shouldBe` (M.fromList [(10, coeff), (2, 5), (3, -7)], offset)
      )
      [ ("positive", 3, -5, -15)
      , ("negative", -3, -5, 15)
      , ("fractional", 2 % 3, -5 % 7, -10 % 21)
      , ("zero", 0, -5, 0)
      ]

    it "renames the variable even when the shift is zero" $ do
      shiftVarInMap 1 10 0 (M.singleton 1 (2 % 3))
        `shouldBe` (M.singleton 10 (2 % 3), 0)

    it "preserves evaluation under originalVar = shiftedVar + shift" $
      property $
        \(coeff :: Rational) (otherCoeff :: Rational) (shift :: Rational) (shiftedValue :: Rational) (otherValue :: Rational) ->
          let coeffs = M.fromList [(1, coeff), (2, otherCoeff)]
              (shiftedCoeffs, offset) = shiftVarInMap 1 10 shift coeffs
              values = M.fromList [(10, shiftedValue), (2, otherValue)]
          in  sum (M.intersectionWith (*) shiftedCoeffs values) + offset
                == coeff * (shiftedValue + shift) + otherCoeff * otherValue

  describe "splitVarInMap" $ do
    it "leaves an empty map unchanged" $ do
      splitVarInMap 1 10 11 M.empty `shouldBe` M.empty

    it "leaves unrelated variables unchanged" $ do
      let coeffs = M.fromList [(2, 5), (3, -7)]
      splitVarInMap 1 10 11 coeffs `shouldBe` coeffs

    mapM_
      ( \(label, coeff) ->
          it ("splits a " ++ label ++ " coefficient into opposite signed terms") $ do
            let coeffs = M.fromList [(1, coeff), (2, 5), (3, -7)]
            splitVarInMap 1 10 11 coeffs
              `shouldBe` M.fromList [(10, coeff), (11, -coeff), (2, 5), (3, -7)]
      )
      [("positive", 3), ("negative", -3), ("fractional", 2 % 3), ("zero", 0)]

    it "preserves evaluation under originalVar = positiveVar - negativeVar" $
      property $
        \(coeff :: Rational) (otherCoeff :: Rational) (positiveValue :: Rational) (negativeValue :: Rational) (otherValue :: Rational) ->
          let coeffs = M.fromList [(1, coeff), (2, otherCoeff)]
              splitCoeffs = splitVarInMap 1 10 11 coeffs
              values = M.fromList [(10, positiveValue), (11, negativeValue), (2, otherValue)]
          in  sum (M.intersectionWith (*) splitCoeffs values)
                == coeff * (positiveValue - negativeValue) + otherCoeff * otherValue

  describe "applyTransform and applyTransforms" $ do
    describe "Unit tests" $ do
      it "applyTransforms applies the shift to the added upper bound" $ do
        -- The upper bound is added on the original variable, so the Shift applied
        -- afterwards must rewrite that constraint too: x = x' + 2 with x <= 5
        -- becomes x' <= 3.
        let obj = Max (M.fromList [(1, 1)])
            transforms = [Shift 1 10 2, AddUpperBound 1 5]
        let (newObj, newConstraints) = applyTransforms transforms obj []
        newObj `shouldBe` Max (M.fromList [(10, 1)])
        newConstraints `shouldBe` [LEQ (M.fromList [(10, 1)]) 3]

      it "applyTransform Shift transforms objective and constraints" $ do
        let obj = Max (M.fromList [(1, 2)])
            constraints = [LEQ (M.fromList [(1, 1)]) 10]
            transform = Shift 1 10 (-5)
        let (newObj, newConstraints) = applyTransform transform (obj, constraints)
        newObj `shouldBe` Max (M.fromList [(10, 2)])
        newConstraints `shouldBe` [LEQ (M.fromList [(10, 1)]) 15]

      it "applyTransform Split transforms objective and constraints" $ do
        let obj = Max (M.fromList [(1, 3)])
            constraints = [LEQ (M.fromList [(1, 1)]) 10]
            transform = Split 1 10 11
        let (newObj, newConstraints) = applyTransform transform (obj, constraints)
        newObj `shouldBe` Max (M.fromList [(10, 3), (11, -3)])
        newConstraints `shouldBe` [LEQ (M.fromList [(10, 1), (11, -1)]) 10]

      it "applyTransforms applies multiple transforms in order" $ do
        let obj = Max (M.fromList [(1, 1), (2, 1)])
            constraints = [LEQ (M.fromList [(1, 1), (2, 1)]) 10]
            transforms = [Shift 1 10 5, Shift 2 11 3]
        let (newObj, newConstraints) = applyTransforms transforms obj constraints
        newObj `shouldBe` Max (M.fromList [(10, 1), (11, 1)])
        -- Both shifts are subtracted from the right-hand side
        newConstraints `shouldBe` [LEQ (M.fromList [(10, 1), (11, 1)]) 2]

      it "applyTransform Fix substitutes the constant into the objective and constraints" $ do
        -- x₂ = 3, so 2x₁ + 3x₂ becomes 2x₁ and 4x₁ + x₂ <= 10 becomes 4x₁ <= 7.
        let obj = Max (M.fromList [(1, 2), (2, 3)])
            constraints = [LEQ (M.fromList [(1, 4), (2, 1)]) 10]
            transform = Fix 2 3
        let (newObj, newConstraints) = applyTransform transform (obj, constraints)
        newObj `shouldBe` Max (M.fromList [(1, 2)])
        newConstraints `shouldBe` [LEQ (M.fromList [(1, 4)]) 7]

      it "applyTransform Fix leaves a constraint that becomes constant empty" $ do
        -- 3x₂ <= 5 with x₂ = 2 becomes the contradiction 0 <= -1.
        let constraints = [LEQ (M.singleton 2 3) 5]
        applyTransformToConstraints (Fix 2 2) constraints `shouldBe` [LEQ M.empty (-1)]

      it "applyTransformToObjective Fix leaves the objective alone when it omits the variable" $ do
        let obj = Max (M.fromList [(1, 2)])
        applyTransformToObjective (Fix 2 3) obj `shouldBe` obj

  describe "unapplyTransformToVarMap and unapplyTransformsToVarMap" $ do
    describe "Unit tests" $ do
      it "unapplyTransformToVarMap AddUpperBound leaves result unchanged" $ do
        let varVals = M.fromList [(1, 7)]
            transform = AddUpperBound 1 5
        unapplyTransformToVarMap transform varVals `shouldBe` varVals

      it "unapplyTransformToVarMap Shift recovers original variable value" $ do
        -- originalVar = shiftedVar + shiftBy
        -- If shiftedVar = 15 and shiftBy = -5, then originalVar = 10
        let varVals = M.fromList [(10, 15)]
            transform = Shift 1 10 (-5)
        let newVarVals = unapplyTransformToVarMap transform varVals
        M.lookup 1 newVarVals `shouldBe` Just 10
        M.lookup 10 newVarVals `shouldBe` Nothing

      it "unapplyTransformToVarMap Split recovers original variable value" $ do
        -- originalVar = posVar - negVar
        -- If posVar = 8 and negVar = 3, then originalVar = 5
        let varVals = M.fromList [(10, 8), (11, 3)]
            transform = Split 1 10 11
        let newVarVals = unapplyTransformToVarMap transform varVals
        M.lookup 1 newVarVals `shouldBe` Just 5
        M.lookup 10 newVarVals `shouldBe` Nothing
        M.lookup 11 newVarVals `shouldBe` Nothing

      it "unapplyTransformToVarMap Split handles negative original value" $ do
        -- originalVar = posVar - negVar
        -- If posVar = 2 and negVar = 7, then originalVar = -5
        let varVals = M.fromList [(10, 2), (11, 7)]
            transform = Split 1 10 11
        let newVarVals = unapplyTransformToVarMap transform varVals
        M.lookup 1 newVarVals `shouldBe` Just (-5)

      it "unapplyTransformsToVarMap applies in correct order (reverse of apply)" $ do
        -- Two shifts: var 1 shifted by -5 to var 10, var 2 shifted by -3 to var 11
        let varVals = M.fromList [(10, 15), (11, 8)]
            transforms = [Shift 1 10 (-5), Shift 2 11 (-3)]
        let newVarVals = unapplyTransformsToVarMap transforms varVals
        M.lookup 1 newVarVals `shouldBe` Just 10
        M.lookup 2 newVarVals `shouldBe` Just 5

      it "unapplyTransformToVarMap Fix inserts the fixed value" $ do
        let varVals = M.fromList [(5, 7)]
            transform = Fix 1 (3 % 2)
        unapplyTransformToVarMap transform varVals `shouldBe` M.fromList [(1, 3 % 2), (5, 7)]

  describe "preprocess" $ do
    describe "Unit tests" $ do
      it "returns empty transforms for all NonNegative domains" $ do
        let obj = Max (M.fromList [(1, 1), (2, 1)])
            constraints = [LEQ (M.fromList [(1, 1), (2, 1)]) 10]
            domainMap = VarDomainMap $ M.fromList [(1, nonNegative), (2, nonNegative)]
        let (newObjs, newConstraints, transforms) =
              preprocess (collectAllVars [obj] constraints) [obj] domainMap constraints
        transforms `shouldBe` []
        newObjs `shouldBe` [obj]
        newConstraints `shouldBe` constraints

      it "generates Shift for positive lower bounds" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(1, 1)]) 10]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly 5)]
        let (newObjs, newConstraints, transforms) =
              preprocess (collectAllVars [obj] constraints) [obj] domainMap constraints
        transforms `shouldBe` [Shift 1 2 5]
        newObjs `shouldBe` [Max (M.fromList [(2, 1)])]
        newConstraints `shouldBe` [LEQ (M.fromList [(2, 1)]) 5] -- shifted original only, no GEQ row
      it "generates Shift for negative lower bounds" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(1, 1)]) 10]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-5))]
        let (_, _, transforms) =
              preprocess (collectAllVars [obj] constraints) [obj] domainMap constraints
        length transforms `shouldBe` 1
        case head transforms of
          Shift {..} -> do
            originalVar `shouldBe` 1
            shiftBy `shouldBe` (-5)
          _ -> expectationFailure "Expected Shift transform"

      it "generates Split for unbounded domains" $ do
        let obj = Max (M.fromList [(1, 1)])
            constraints = [LEQ (M.fromList [(1, 1)]) 10]
            domainMap = VarDomainMap $ M.fromList [(1, unbounded)]
        let (_, _, transforms) =
              preprocess (collectAllVars [obj] constraints) [obj] domainMap constraints
        length transforms `shouldBe` 1
        case head transforms of
          Split {..} -> originalVar `shouldBe` 1
          _ -> expectationFailure "Expected Split transform"

      it "handles mixed domain types" $ do
        let obj = Max (M.fromList [(1, 1), (2, 1), (3, 1)])
            constraints = [LEQ (M.fromList [(1, 1), (2, 1), (3, 1)]) 10]
            domainMap =
              VarDomainMap $
                M.fromList
                  [(1, nonNegative), (2, lowerBoundOnly 5), (3, lowerBoundOnly (-3))]
        let (_, _, transforms) =
              preprocess (collectAllVars [obj] constraints) [obj] domainMap constraints
        -- Should have Shift for var 2, Shift for var 3
        length transforms `shouldBe` 2
      it "assigns fresh variables strictly greater than maxVar (no collision)" $ do
        -- Reproduces the off-by-one bug: when maxVar (not maxVar+1) was used as
        -- the fresh-var seed, a Shift on a lower-id variable could reuse a
        -- higher-id variable's id, causing coefficient corruption via M.insert.
        -- Variables: x=1 (Shift, negative bound), y=2 (NonNegative, no fresh var)
        -- foldr processes y first (no fresh var consumed), then x.
        -- With fix: x gets fresh var 3 (maxVar+1). Bug: x would get var 2 (collision).
        let obj = Max (M.fromList [(1, 3), (2, -1)])
            constraints = [LEQ (M.fromList [(1, 3), (2, -1)]) 0]
            domainMap = VarDomainMap $ M.fromList [(1, lowerBoundOnly (-1)), (2, nonNegative)]
            (_, _, transforms) =
              preprocess (collectAllVars [obj] constraints) [obj] domainMap constraints
            originalVars = Set.fromList [1, 2]
            freshVarIds =
              [shiftedVar | Shift _ shiftedVar _ <- transforms]
                ++ [v | Split _ v _ <- transforms]
                ++ [v | Split _ _ v <- transforms]
        -- No fresh var should equal an existing variable
        freshVarIds `shouldSatisfy` all (`Set.notMember` originalVars)
        -- The single Shift should use var 3 (maxVar + 1), not var 2 (maxVar)
        case transforms of
          [Shift {originalVar = 1, shiftedVar = sv}] -> sv `shouldBe` 3
          _ -> expectationFailure "Expected exactly one Shift 1->3 transform"

      it "shifts the upper bound of a bounded range onto the fresh variable" $ do
        -- boundedRange 2 5 becomes Shift 1 2 2 plus AddUpperBound 1 5, and the
        -- shift rewrites the added upper bound: 2 <= 5 - 2 = 3, i.e. the single
        -- row LEQ {2: 1} 3, which is feasible at the origin.
        let obj = Max (M.fromList [(1, 1)])
            constraints = []
            domainMap = VarDomainMap $ M.fromList [(1, boundedRange 2 5)]
            (newObjs, newConstraints, transforms) =
              preprocess (collectAllVars [obj] constraints) [obj] domainMap constraints
        transforms `shouldBe` [Shift 1 2 2, AddUpperBound 1 5]
        newObjs `shouldBe` [Max (M.fromList [(2, 1)])]
        newConstraints `shouldBe` [LEQ (M.fromList [(2, 1)]) 3]

      it "transforms the constraints independently of the number of objectives" $ do
        -- LPPaver2 passes two objectives per variable. The constraints must be
        -- transformed once and must not depend on how many objectives are solved
        -- over them.
        let constraints =
              [ LEQ (M.fromList [(1, 1), (2, 1)]) 10
              , GEQ (M.fromList [(2, 1), (3, -1)]) (-2)
              ]
            objectives =
              [ Max (M.fromList [(1, 1)])
              , Min (M.fromList [(2, 1)])
              , Max (M.fromList [(1, 1), (2, -1)])
              ]
            domainMap =
              VarDomainMap $
                M.fromList [(1, boundedRange 1 5), (2, unbounded), (3, lowerBoundOnly (-2))]
            (_, transformedWithOne, transformsWithOne) =
              preprocess
                (collectAllVars (take 1 objectives) constraints)
                (take 1 objectives)
                domainMap
                constraints
            (_, transformedWithThree, transformsWithThree) =
              preprocess
                (collectAllVars objectives constraints)
                objectives
                domainMap
                constraints
        -- The extra objectives add no variable that the first one does not already
        -- reach through the constraints, so the transforms and the transformed rows
        -- are identical.
        transformsWithThree `shouldBe` transformsWithOne
        transformedWithThree `shouldBe` transformedWithOne

  describe "positive lower bounds are shifted" $ do
    let -- A three-variable box with one real constraint. Every lower bound is
        -- positive, so a GEQ row per bound would need an artificial variable each.
        domainMap =
          VarDomainMap $
            M.fromList
              [ (1, boundedRange (3 % 10) (1 % 2))
              , (2, boundedRange 1 2)
              , (3, boundedRange 1 2)
              ]
        constraints = [LEQ (M.fromList [(1, 1), (2, 1), (3, -1)]) 1]
        objectives = [Min (M.fromList [(1, 1)]), Max (M.fromList [(1, 1)])]

    it "do not create artificial variables" $ do
      let (_, transformedConstraints, _) =
            preprocess (collectAllVars objectives constraints) objectives domainMap constraints
      mFeasibleSystem <- runNoLoggingT $ findFeasibleSolution transformedConstraints
      case mFeasibleSystem of
        Nothing -> expectationFailure "Expected the shifted system to be feasible"
        Just feasibleSystem -> feasibleSystem.artificialVars `shouldBe` []

    it "give the same optima as before" $ do
      actualResult <- runNoLoggingT $ twoPhaseSimplex domainMap objectives constraints
      case actualResult of
        SimplexResult _ [ObjectiveResult minObj (Optimal minVals), ObjectiveResult maxObj (Optimal maxVals)] _ _ -> do
          computeObjective minObj minVals `shouldBe` (3 % 10)
          computeObjective maxObj maxVals `shouldBe` (1 % 2)
        _ -> expectationFailure "Expected optimal results for both objectives"

  describe "artificial variable construction" $ do
    -- One rule decides whether a standard-form row needs an artificial variable:
    -- it is needed when the row has no basic variable, or when the basic variable
    -- cannot be non-negative there. A GEQ row gets a slack with coefficient -1,
    -- which no non-negative slack value can satisfy against a positive rhs; a LEQ
    -- row's slack satisfies it; an EQ row has no basic variable at all.
    -- 'findFeasibleSolution' assumes every variable is non-negative.
    it "creates exactly one artificial variable for a GEQ row" $ do
      mfs <- runNoLoggingT $ findFeasibleSolution [GEQ (M.singleton 1 1) 2]
      case mfs of
        Nothing -> expectationFailure "x1 >= 2 is feasible for a non-negative x1"
        Just feasible -> length feasible.artificialVars `shouldBe` 1

    it "creates no artificial variable for a LEQ row" $ do
      mfs <- runNoLoggingT $ findFeasibleSolution [LEQ (M.singleton 1 1) 2]
      case mfs of
        Nothing -> expectationFailure "x1 <= 2 is feasible for a non-negative x1"
        Just feasible -> feasible.artificialVars `shouldBe` []

    it "creates exactly one artificial variable for an EQ row" $ do
      mfs <- runNoLoggingT $ findFeasibleSolution [EQ (M.singleton 1 1) 2]
      case mfs of
        Nothing -> expectationFailure "x1 = 2 is feasible for a non-negative x1"
        Just feasible -> length feasible.artificialVars `shouldBe` 1

  describe "pivot" $ do
    -- A three-row dictionary over the non-basic variables x1, x2 and x3, with
    -- basic variables x4, x5 and x6 and an objective row z:
    --
    --   x4 = 2 - x1 - x2 + x3
    --   x5 = 5 + x1 - 2x2
    --   x6 = 4 - x1 + 2x3
    --   z  = 2 + 3x1 + 4x2 - x3
    let dictionary :: Dict
        dictionary =
          M.fromList
            [ (4, DictValue (M.fromList [(1, -1), (2, -1), (3, 1)]) 2)
            , (5, DictValue (M.fromList [(1, 1), (2, -2)]) 5)
            , (6, DictValue (M.fromList [(1, -1), (3, 2)]) 4)
            , (7, DictValue (M.fromList [(1, 3), (2, 4), (3, -1)]) 2)
            ]

    it "replaces the leaving row with the solved entering row and substitutes it into the rest" $ do
      let pivoted = pivot 6 1 dictionary
      -- x1 leaves the non-basics: x6 = 4 - x1 + 2x3, so x1 = 4 + 2x3 - x6.
      -- Substituting that into each other row gives the hand-computed rows:
      --
      --   x4 = 2 - (4 + 2x3 - x6) - x2 + x3 = -2 - x2 - x3 + x6
      --   x5 = 5 + (4 + 2x3 - x6) - 2x2     = 9 - 2x2 + 2x3 - x6
      --   z  = 2 + 3(4 + 2x3 - x6) + 4x2 - x3 = 14 + 4x2 + 5x3 - 3x6
      M.keys pivoted `shouldBe` [1, 4, 5, 7]
      pivoted
        `shouldBe` M.fromList
          [ (1, DictValue (M.fromList [(3, 2), (6, -1)]) 4)
          , (4, DictValue (M.fromList [(2, -1), (3, -1), (6, 1)]) (-2))
          , (5, DictValue (M.fromList [(2, -2), (3, 2), (6, -1)]) 9)
          , (7, DictValue (M.fromList [(2, 4), (3, 5), (6, -3)]) 14)
          ]
      -- Whatever the rows look like, the pivot must not change the solution
      -- the dictionary defines: at non-basics zero a row keyed by b reads
      -- x_b = constant + sum of coeff * variable, and the pivoted values must
      -- satisfy every equation of the original dictionary.
      let solution = M.map (.constant) pivoted
          rowValue DictValue {varMapSum, constant} =
            constant + sum [coeff * M.findWithDefault 0 var solution | (var, coeff) <- M.toList varMapSum]
      mapM_
        (\(basicVar, row) -> rowValue row `shouldBe` M.findWithDefault 0 basicVar solution)
        (M.toList dictionary)

  -- ===========================================================================
  -- Property-based tests
  -- ===========================================================================

  describe "Property-based tests" $ do
    describe "collectAllVars properties" $ do
      it "result is non-empty when objective is non-empty" $
        property $
          \(NonEmpty coeffs :: NonEmptyList (Int, Rational)) ->
            let obj = Max (M.fromList [(fromIntegral (abs k `mod` 100 + 1), v) | (k, v) <- coeffs])
            in  not (Set.null (collectAllVars [obj] []))

      it "result contains all objective variables" $
        property $
          \(vars :: [Int]) ->
            let posVars = filter (> 0) (map abs vars)
                obj = Max (M.fromList [(fromIntegral v, 1) | v <- take 5 posVars])
            in  all (`Set.member` collectAllVars [obj] []) (M.keys $ case obj of Max m -> m; Min m -> m)

    describe "getTransform properties" $ do
      it "NonNegative always produces empty list" $
        property $
          \(nextVar :: Int) (v :: Int) ->
            getTransform (fromIntegral (abs nextVar + 1)) (fromIntegral (abs v + 1)) nonNegative == ([], 0)

      it "lowerBoundOnly 0 produces empty list" $
        property $
          \(nextVar :: Int) (v :: Int) ->
            getTransform (fromIntegral (abs nextVar + 1)) (fromIntegral (abs v + 1)) (lowerBoundOnly 0) == ([], 0)

      it "positive lowerBoundOnly produces Shift with that offset" $
        property $
          \(Positive bound :: Positive Rational) (nextVar :: Int) (v :: Int) ->
            case getTransform (fromIntegral (abs nextVar + 1)) (fromIntegral (abs v + 1)) (lowerBoundOnly bound) of
              ([Shift origVar shiftedVar shiftBy], 1) ->
                origVar == fromIntegral (abs v + 1) && shiftedVar == fromIntegral (abs nextVar + 1) && shiftBy == bound
              _ -> False

      it "negative lowerBoundOnly produces Shift" $
        property $
          \(Positive bound :: Positive Rational) (nextVar :: Int) (v :: Int) ->
            let negBound = negate bound
            in  case getTransform (fromIntegral (abs nextVar + 1)) (fromIntegral (abs v + 1)) (lowerBoundOnly negBound) of
                  ([Shift origVar _ shiftBy], 1) -> origVar == fromIntegral (abs v + 1) && shiftBy == negBound
                  _ -> False

      it "unbounded produces Split" $
        property $
          \(nextVar :: Int) (v :: Int) ->
            case getTransform (fromIntegral (abs nextVar + 1)) (fromIntegral (abs v + 1)) unbounded of
              ([Split origVar _ _], 2) -> origVar == fromIntegral (abs v + 1)
              _ -> False

      it "boundedRange produces both lower and upper bound transforms" $
        property $
          \(lower :: Rational) (Positive delta :: Positive Rational) (nextVar :: Int) (v :: Int) ->
            let upper = lower + delta -- ensure upper > lower
            in  case getTransform (fromIntegral (abs nextVar + 1)) (fromIntegral (abs v + 1)) (boundedRange lower upper) of
                  (transforms, _) ->
                    any (\case AddUpperBound var u -> var == fromIntegral (abs v + 1) && u == upper; _ -> False) transforms

      it "coincident bounds produce a single Fix and consume no fresh variable" $
        property $
          \(fixedValue :: Rational) (nextVar :: Int) (v :: Int) ->
            getTransform (fromIntegral (abs nextVar + 1)) (fromIntegral (abs v + 1)) (boundedRange fixedValue fixedValue)
              == ([Fix (fromIntegral (abs v + 1)) fixedValue], 0)

    describe "preprocess fresh variable invariance" $ do
      it "fresh variables are above original vars and pairwise distinct" $
        property $
          \(Positive shiftMagnitude :: Positive Rational) (extraBounds :: [Rational]) ->
            let -- Always include Split, Shift, and a higher non-fresh variable.
                -- With the old maxVar seed, Shift var 20 reused original var 30.
                coreEntries =
                  [ (1, unbounded)
                  , (20, lowerBoundOnly (negate shiftMagnitude))
                  , (30, nonNegative)
                  ]
                -- Add up to 5 generated extras below var 20, still mixing domain types.
                buildExtra i b
                  | i `mod` 3 == 0 = (i + 10, nonNegative)
                  | i `mod` 3 == 1 = (i + 10, lowerBoundOnly (negate (abs b + 1)))
                  | otherwise = (i + 10, unbounded)
                domainEntries = coreEntries ++ zipWith buildExtra [0 ..] (take 5 extraBounds)
                allVars = map fst domainEntries
                domainMap = VarDomainMap $ M.fromList domainEntries
                obj = Max (M.fromList [(v, 1) | v <- allVars])
                constraints = [LEQ (M.fromList [(v, 1) | v <- allVars]) 100]
                (_, _, transforms) =
                  preprocess (collectAllVars [obj] constraints) [obj] domainMap constraints
                origVarSet = Set.fromList allVars
                freshVarIds =
                  [v | Shift _ v _ <- transforms]
                    ++ [v | Split _ v _ <- transforms]
                    ++ [v | Split _ _ v <- transforms]
                freshVarSet = Set.fromList freshVarIds
                maxOriginalVar = Set.findMax origVarSet
                hasShift = any (\case Shift {} -> True; _ -> False) transforms
                hasSplit = any (\case Split {} -> True; _ -> False) transforms
            in  hasShift
                  && hasSplit
                  && all (> maxOriginalVar) freshVarIds
                  && Set.size freshVarSet == length freshVarIds

    describe "applyShiftToConstraint properties" $ do
      it "RHS adjustment follows formula: newRHS = oldRHS - coeff * shiftBy" $
        property $
          \(coeff :: Rational) (oldRHS :: Rational) (shiftBy :: Rational) ->
            coeff
              /= 0
              ==> let constraint = LEQ (M.fromList [(1, coeff)]) oldRHS
                      newRHS = (applyShiftToConstraint 1 10 shiftBy constraint).rhs
                  in  newRHS == oldRHS - coeff * shiftBy

      it "preserves constraint type (LEQ stays LEQ)" $
        property $
          \(coeff :: Rational) (rhs :: Rational) (shiftBy :: Rational) ->
            coeff
              /= 0
              ==> let constraint = LEQ (M.fromList [(1, coeff)]) rhs
                  in  case applyShiftToConstraint 1 10 shiftBy constraint of
                        LEQ {} -> True
                        _ -> False

      it "preserves constraint type (GEQ stays GEQ)" $
        property $
          \(coeff :: Rational) (rhs :: Rational) (shiftBy :: Rational) ->
            coeff
              /= 0
              ==> let constraint = GEQ (M.fromList [(1, coeff)]) rhs
                  in  case applyShiftToConstraint 1 10 shiftBy constraint of
                        GEQ {} -> True
                        _ -> False

    describe "applySplitToConstraint properties" $ do
      it "preserves RHS value" $
        property $
          \(coeff :: Rational) (rhs :: Rational) ->
            coeff
              /= 0
              ==> let constraint = LEQ (M.fromList [(1, coeff)]) rhs
                      newRHS = (applySplitToConstraint 1 10 11 constraint).rhs
                  in  newRHS == rhs

      it "negVar coefficient is negation of posVar coefficient" $
        property $
          \(coeff :: Rational) (rhs :: Rational) ->
            coeff
              /= 0
              ==> let constraint = LEQ (M.fromList [(1, coeff)]) rhs
                      m = (applySplitToConstraint 1 10 11 constraint).lhs
                      posCoeff = M.findWithDefault 0 10 m
                      negCoeff = M.findWithDefault 0 11 m
                  in  negCoeff == negate posCoeff

    describe "unapplyTransformToVarMap Shift properties" $ do
      it "recovers originalVar = shiftedVar + shiftBy" $
        property $
          \(shiftedVal :: Rational) (shiftBy :: Rational) ->
            let varMap = M.fromList [(5, 100), (10, shiftedVal)]
                transform = Shift 1 10 shiftBy
                newVarMap = unapplyTransformToVarMap transform varMap
            in  M.lookup 1 newVarMap == Just (shiftedVal + shiftBy)

      it "removes shifted variable from result" $
        property $
          \(shiftedVal :: Rational) (shiftBy :: Rational) ->
            let varMap = M.fromList [(5, 100), (10, shiftedVal)]
                transform = Shift 1 10 shiftBy
                newVarMap = unapplyTransformToVarMap transform varMap
            in  M.lookup 10 newVarMap == Nothing

    describe "unapplyTransformToVarMap Split properties" $ do
      it "recovers originalVar = posVar - negVar" $
        property $
          \(posVal :: Rational) (negVal :: Rational) ->
            let varMap = M.fromList [(5, 100), (10, posVal), (11, negVal)]
                transform = Split 1 10 11
                newVarMap = unapplyTransformToVarMap transform varMap
            in  M.lookup 1 newVarMap == Just (posVal - negVal)

      it "removes pos and neg variables from result" $
        property $
          \(posVal :: Rational) (negVal :: Rational) ->
            let varMap = M.fromList [(5, 100), (10, posVal), (11, negVal)]
                transform = Split 1 10 11
                newVarMap = unapplyTransformToVarMap transform varMap
            in  M.lookup 10 newVarMap == Nothing
                  && M.lookup 11 newVarMap == Nothing

    describe "Round-trip properties" $ do
      it "Shift transform and unapply is identity for variable value" $
        property $
          \(origVal :: Rational) (shiftBy :: Rational) ->
            shiftBy
              < 0
              ==> let shiftedVal -- Only negative shifts are valid
                        =
                        origVal - shiftBy -- shiftedVar = originalVar - shiftBy
                      varMap = M.fromList [(5, 100), (10, shiftedVal)]
                      transform = Shift 1 10 shiftBy
                      newVarMap = unapplyTransformToVarMap transform varMap
                  in  M.lookup 1 newVarMap == Just origVal

      it "Split with posVal=origVal and negVal=0 gives correct value for positive origVal" $
        property $
          \(Positive origVal :: Positive Rational) ->
            let varMap = M.fromList [(5, 100), (10, origVal), (11, 0)]
                transform = Split 1 10 11
                newVarMap = unapplyTransformToVarMap transform varMap
            in  M.lookup 1 newVarMap == Just origVal

      it "Split with posVal=0 and negVal=-origVal gives correct value for negative origVal" $
        property $
          \(Positive origVal :: Positive Rational) ->
            let negOrigVal = negate origVal
                varMap = M.fromList [(5, 100), (10, 0), (11, origVal)]
                transform = Split 1 10 11
                newVarMap = unapplyTransformToVarMap transform varMap
            in  M.lookup 1 newVarMap == Just negOrigVal

  describe "twoPhaseSimplex with upperBoundOnly domain" $ do
    it "Max x\x2081 with x\x2081 \x2264 10 (upper bound only): x\x2081 unconstrained below, unbounded" $ do
      -- upperBoundOnly means no lower bound (split) + upper bound
      -- Max x\x2081 with only x\x2081 \x2264 10: unbounded below, but maximizing so optimal at 10
      let obj = Max (M.fromList [(1, 1)])
          constraints = []
          domainMap = VarDomainMap $ M.fromList [(1, upperBoundOnly 10)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        M.findWithDefault 0 1 varMap `shouldBe` 10

    it "Min x\x2081 with x\x2081 \x2264 10 (upper bound only): unbounded (no lower bound)" $ do
      let obj = Min (M.fromList [(1, 1)])
          constraints = []
          domainMap = VarDomainMap $ M.fromList [(1, upperBoundOnly 10)]
      actualResult <- solveWith domainMap [obj] constraints
      expectUnbounded actualResult

    it "Max x\x2081 with x\x2081 \x2264 5 and x\x2081 + x\x2082 \x2264 8, x\x2082 upperBoundOnly 3" $ do
      let obj = Max (M.fromList [(1, 1), (2, 1)])
          constraints = [LEQ (M.fromList [(1, 1), (2, 1)]) 8]
          domainMap = VarDomainMap $ M.fromList [(1, upperBoundOnly 5), (2, upperBoundOnly 3)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        let x1 = M.findWithDefault 0 1 varMap
            x2 = M.findWithDefault 0 2 varMap
        x1 `shouldSatisfy` (<= 5)
        x2 `shouldSatisfy` (<= 3)
        computeObjective obj varMap `shouldBe` 8

    it "Min x\x2081 with x\x2081 \x2264 5, x\x2081 \x2265 -3: optimal at lower bound" $ do
      let obj = Min (M.fromList [(1, 1)])
          constraints = [GEQ (M.fromList [(1, 1)]) (-3)]
          domainMap = VarDomainMap $ M.fromList [(1, upperBoundOnly 5)]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        M.lookup 1 varMap `shouldBe` Just (-3)

  describe "twoPhaseSimplex with fully-negative boundedRange" $ do
    it "Max x\x2081 with -10 \x2264 x\x2081 \x2264 -2: optimal at x\x2081=-2" $ do
      let obj = Max (M.fromList [(1, 1)])
          constraints = []
          domainMap = VarDomainMap $ M.fromList [(1, boundedRange (-10) (-2))]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        M.lookup 1 varMap `shouldBe` Just (-2)

    it "Min x\x2081 with -10 \x2264 x\x2081 \x2264 -2: optimal at x\x2081=-10" $ do
      let obj = Min (M.fromList [(1, 1)])
          constraints = []
          domainMap = VarDomainMap $ M.fromList [(1, boundedRange (-10) (-2))]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        M.lookup 1 varMap `shouldBe` Just (-10)

    it "Max x\x2081 + x\x2082 with -8 \x2264 x\x2081 \x2264 -1, -6 \x2264 x\x2082 \x2264 -2" $ do
      let obj = Max (M.fromList [(1, 1), (2, 1)])
          constraints = []
          domainMap = VarDomainMap $ M.fromList [(1, boundedRange (-8) (-1)), (2, boundedRange (-6) (-2))]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        M.lookup 1 varMap `shouldBe` Just (-1)
        M.lookup 2 varMap `shouldBe` Just (-2)
        computeObjective obj varMap `shouldBe` (-3)

    it "Min x\x2081 + x\x2082 with -8 \x2264 x\x2081 \x2264 -1, -6 \x2264 x\x2082 \x2264 -2" $ do
      let obj = Min (M.fromList [(1, 1), (2, 1)])
          constraints = []
          domainMap = VarDomainMap $ M.fromList [(1, boundedRange (-8) (-1)), (2, boundedRange (-6) (-2))]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        M.lookup 1 varMap `shouldBe` Just (-8)
        M.lookup 2 varMap `shouldBe` Just (-6)
        computeObjective obj varMap `shouldBe` (-14)

    it "Max x\x2081 with -5 \x2264 x\x2081 \x2264 -1 and x\x2081 + x\x2082 \x2264 0, x\x2082 in [-5, -1]" $ do
      -- With constraint x\x2081 + x\x2082 \x2264 0, and both negative ranges
      let obj = Max (M.fromList [(1, 1)])
          constraints = [LEQ (M.fromList [(1, 1), (2, 1)]) 0]
          domainMap = VarDomainMap $ M.fromList [(1, boundedRange (-5) (-1)), (2, boundedRange (-5) (-1))]
      actualResult <- solveWith domainMap [obj] constraints
      expectOptimalValues actualResult $ \varMap -> do
        let x1 = M.findWithDefault 0 1 varMap
            x2 = M.findWithDefault 0 2 varMap
        x1 `shouldBe` (-1)
        (x1 + x2) `shouldSatisfy` (<= 0)

  describe "postprocess" $ do
    it "passes through Unbounded unchanged" $ do
      let originalVars = Set.fromList [1, 2]
          transforms = [Shift 1 3 (-5)]
      postprocess originalVars transforms Unbounded `shouldBe` Unbounded

    it "filters to original variables only" $ do
      let originalVars = Set.fromList [1, 2]
          transforms = []
          -- varMap has original vars and some extra (slack/artificial)
          varMap = M.fromList [(1, 5), (2, 10), (3, 99), (4, 100)]
      postprocess originalVars transforms (Optimal varMap) `shouldBe` Optimal (M.fromList [(1, 5), (2, 10)])

    it "unapplies Shift transform and filters" $ do
      -- Shift: original var 1 was shifted to var 3 with offset -5
      -- In transformed space: var 3 = 8, meaning original var 1 = 8 + (-5) = 3
      let originalVars = Set.fromList [1]
          transforms = [Shift 1 3 (-5)]
          varMap = M.fromList [(3, 8)]
      postprocess originalVars transforms (Optimal varMap) `shouldBe` Optimal (M.fromList [(1, 3)])

    it "unapplies Split transform and filters" $ do
      -- Split: original var 1 was split into pos var 3 and neg var 4
      -- original var 1 = var 3 - var 4
      let originalVars = Set.fromList [1]
          transforms = [Split 1 3 4]
          varMap = M.fromList [(3, 7), (4, 2)]
      postprocess originalVars transforms (Optimal varMap) `shouldBe` Optimal (M.fromList [(1, 5)])

    it "unapplies multiple transforms and filters" $ do
      -- var 1: Shift by -3 to var 3
      -- var 2: Split into vars 4 and 5
      let originalVars = Set.fromList [1, 2]
          transforms = [Shift 1 3 (-3), Split 2 4 5]
          varMap = M.fromList [(3, 10), (4, 6), (5, 1)]
      postprocess originalVars transforms (Optimal varMap)
        `shouldBe` Optimal (M.fromList [(1, 7), (2, 5)])

    it "returns empty map when no original vars have values" $ do
      let originalVars = Set.fromList [1]
          transforms = []
          varMap = M.fromList [(2, 5)]
      postprocess originalVars transforms (Optimal varMap) `shouldBe` Optimal M.empty

  describe "prettyShowVarLitMapSum" $ do
    it "shows empty map as empty string" $ do
      prettyShowVarLitMapSum M.empty `shouldBe` ""

    it "shows single positive coefficient" $ do
      prettyShowVarLitMapSum (M.fromList [(1, 3)]) `shouldBe` "3 * 1"

    it "shows single negative coefficient with parentheses" $ do
      prettyShowVarLitMapSum (M.fromList [(1, -2)]) `shouldBe` "(-2) * 1"

    it "shows positive and negative fractional coefficients exactly" $ do
      prettyShowVarLitMapSum (M.fromList [(1, 1 % 2), (2, (-3) % 4)])
        `shouldBe` "1 / 2 * 1 + (-3 / 4) * 2"

    it "shows multiple coefficients" $ do
      let result = prettyShowVarLitMapSum (M.fromList [(1, 2), (2, 3)])
      result `shouldBe` "2 * 1 + 3 * 2"

  describe "prettyShowPolyConstraint" $ do
    it "shows LEQ constraint" $ do
      prettyShowPolyConstraint (LEQ (M.fromList [(1, 2)]) 10) `shouldBe` "2 * 1" ++ " <= " ++ show (10 :: Rational)

    it "shows GEQ constraint" $ do
      prettyShowPolyConstraint (GEQ (M.fromList [(1, 1)]) 5) `shouldBe` "1 * 1" ++ " >= " ++ show (5 :: Rational)

    it "shows EQ constraint" $ do
      prettyShowPolyConstraint (EQ (M.fromList [(1, 1)]) 3) `shouldBe` "1 * 1" ++ " == " ++ show (3 :: Rational)

  describe "prettyShowObjectiveFunction" $ do
    it "shows Max objective" $ do
      prettyShowObjectiveFunction (Max (M.fromList [(1, 2)])) `shouldBe` "max: 2 * 1"

    it "shows Min objective" $ do
      prettyShowObjectiveFunction (Min (M.fromList [(1, 5)])) `shouldBe` "min: 5 * 1"

  describe "twoPhaseSimplex with multiple objectives" $ do
    it "optimizes two objectives over the same feasible region" $ do
      -- Feasible region: x₁ + x₂ ≤ 10, x₁ ≤ 6, x₂ ≤ 8, x₁,x₂ ≥ 0
      -- Max x₁: optimal at x₁=6, x₂=0 (or x₁=6, x₂=4) with obj=6
      -- Max x₂: optimal at x₁=0, x₂=8 (or x₁=2, x₂=8) with obj=8
      let obj1 = Max (M.fromList [(1, 1)]) -- Max x₁
          obj2 = Max (M.fromList [(2, 1)]) -- Max x₂
          constraints =
            [ LEQ (M.fromList [(1, 1), (2, 1)]) 10
            , LEQ (M.fromList [(1, 1)]) 6
            , LEQ (M.fromList [(2, 1)]) 8
            ]
      result <- solveNonNeg [obj1, obj2] constraints
      expectOutcomes
        [ \case
            Optimal varVals -> M.lookup 1 varVals `shouldBe` Just 6
            Unbounded -> expectationFailure "Expected optimal result for obj1"
        , \case
            Optimal varVals -> M.lookup 2 varVals `shouldBe` Just 8
            Unbounded -> expectationFailure "Expected optimal result for obj2"
        ]
        result

    it "handles empty objective list returning feasible system only" $ do
      let constraints = [LEQ (M.fromList [(1, 1)]) 10]
      result <- solveNonNeg [] constraints
      expectOutcomes [] result

    it "handles infeasible system with multiple objectives" $ do
      -- x₁ ≤ 5 and x₁ ≥ 10 is infeasible
      let obj1 = Max (M.fromList [(1, 1)])
          obj2 = Min (M.fromList [(1, 1)])
          constraints =
            [ LEQ (M.fromList [(1, 1)]) 5
            , GEQ (M.fromList [(1, 1)]) 10
            ]
      result <- solveNonNeg [obj1, obj2] constraints
      -- Infeasible, and no objective results
      (result.feasibleSystem, result.objectiveResults) `shouldBe` (Nothing, [])

    it "optimizes Max and Min of same function over feasible region" $ do
      -- Feasible region: 0 ≤ x₁ ≤ 10
      -- Max x₁: optimal at x₁=10
      -- Min x₁: optimal at x₁=0
      let obj1 = Max (M.fromList [(1, 1)])
          obj2 = Min (M.fromList [(1, 1)])
          constraints = [LEQ (M.fromList [(1, 1)]) 10]
          domainMap = VarDomainMap $ M.fromList [(1, nonNegative)]
      result <- solveWith domainMap [obj1, obj2] constraints
      expectOutcomes
        [ \case
            -- Max x₁ should be 10
            Optimal varVals -> M.lookup 1 varVals `shouldBe` Just 10
            Unbounded -> expectationFailure "Expected optimal result for Max x₁"
        , \case
            -- Min x₁ should be 0 (or not present in map if zero)
            Optimal varVals -> M.findWithDefault 0 1 varVals `shouldBe` 0
            Unbounded -> expectationFailure "Expected optimal result for Min x₁"
        ]
        result

    it "handles one unbounded objective among multiple objectives" $ do
      -- x₁ with only a lower bound (non-negative)
      -- Max x₁: unbounded (no upper constraint)
      -- Min x₁ with x₁ ≥ 0: optimal at x₁=0
      let obj1 = Max (M.fromList [(1, 1)]) -- This will be unbounded
          obj2 = Min (M.fromList [(1, 1)]) -- This will have optimal at 0
          constraints = []
          domainMap = VarDomainMap $ M.fromList [(1, nonNegative)]
      result <- solveWith domainMap [obj1, obj2] constraints
      expectOutcomes
        [ \case
            -- Max x₁ should be unbounded
            Optimal _ -> expectationFailure "Expected unbounded result for Max x₁"
            Unbounded -> pure ()
        , \case
            -- Min x₁ should be 0
            Optimal varVals -> M.findWithDefault 0 1 varVals `shouldBe` 0
            Unbounded -> expectationFailure "Expected optimal result for Min x₁"
        ]
        result

  describe "objective-only variable allocation" $ do
    -- Slack and artificial variables must not reuse an id that belongs to a
    -- variable appearing only in an objective. Otherwise the objective reads a
    -- slack variable and the solver silently returns a wrong optimum.
    let constraint = LEQ (M.singleton 1 1) 1
        bothNonNegative = VarDomainMap $ M.fromList [(1, nonNegative), (2, nonNegative)]
        unboundedObjective = Max (M.fromList [(1, 1), (2, 1)])

    it "reports an unbounded phase-two objective over a constraint-only feasible system" $ do
      -- A bare 'findFeasibleSolution' knows nothing about the objective, so it
      -- allocates the slack variable id 2 that the objective uses for x₂.
      -- Reserving the objective's variables makes phase two see them instead.
      actual <- runNoLoggingT $ do
        mfs <- findFeasibleSolutionReserving (collectAllVars [unboundedObjective] [constraint]) [constraint]
        traverse (optimizeFeasibleSystem unboundedObjective) mfs
      case actual of
        Just Unbounded -> pure ()
        result -> expectationFailure $ "Expected a feasible system with an unbounded objective, got " ++ show result

    describe "optimizeFeasibleSystem over a feasible system found without reserving the objective's variables" $ do
      let rejection =
            errorCall
              "optimizeFeasibleSystem: The objective has a nonzero coefficient on a variable id that the feasible system uses for a slack, artificial or objective variable. Build the feasible system with findFeasibleSolutionReserving, reserving the objective's variables."
          optimizeOver constraints objective = runNoLoggingT $ do
            mFeasibleSystem <- findFeasibleSolution constraints
            traverse (optimizeFeasibleSystem objective) mFeasibleSystem
          x1 = M.singleton 1 1

      it "rejects a nonzero coefficient on the slack variable's id" $ do
        -- x2 is in no constraint, so 'findFeasibleSolution' gives its id to the
        -- slack variable.
        mFeasibleSystem <- runNoLoggingT $ findFeasibleSolution [constraint]
        fmap (.slackVars) mFeasibleSystem `shouldBe` Just [2]
        optimizeOver [constraint] unboundedObjective `shouldThrow` rejection

      it "rejects a nonzero coefficient on the solver's objective variable's id" $ do
        mFeasibleSystem <- runNoLoggingT $ findFeasibleSolution [constraint]
        fmap (.objectiveVar) mFeasibleSystem `shouldBe` Just 3
        optimizeOver [constraint] (Max (M.singleton 3 1)) `shouldThrow` rejection

      it "rejects a nonzero coefficient on an artificial variable's id" $ do
        mFeasibleSystem <- runNoLoggingT $ findFeasibleSolution [GEQ x1 1]
        fmap (.artificialVars) mFeasibleSystem `shouldBe` Just [3]
        optimizeOver [GEQ x1 1] (Max (M.singleton 3 (-1))) `shouldThrow` rejection

      it "accepts coefficient zero on the slack variable's id" $ do
        mFeasibleSystem <- runNoLoggingT $ findFeasibleSolution [LEQ x1 5]
        fmap (.slackVars) mFeasibleSystem `shouldBe` Just [2]
        dense <- optimizeOver [LEQ x1 5] (Max (M.fromList [(1, 1), (2, 0)]))
        dense `shouldBe` Just (Optimal (M.fromList [(1, 5)]))

      it "accepts coefficient zero on every kind of allocated id" $ do
        mFeasibleSystem <- runNoLoggingT $ findFeasibleSolution [GEQ x1 1]
        fmap (\feasible -> (feasible.slackVars, feasible.artificialVars, feasible.objectiveVar)) mFeasibleSystem
          `shouldBe` Just ([2], [3], 4)
        allZero <- optimizeOver [GEQ x1 1] (Min (M.fromList [(1, 1), (2, 0), (3, 0), (4, 0)]))
        allZero `shouldBe` Just (Optimal (M.fromList [(1, 1)]))

      it "rejects a nonzero coefficient on one allocated id next to a zero one on another" $ do
        optimizeOver [constraint] (Max (M.fromList [(1, 1), (2, 0), (3, 1)])) `shouldThrow` rejection

      it "rejects a nonzero coefficient in a pure monad too, when the outcome is demanded" $ do
        let feasible =
              FeasibleSystem
                { dict = M.fromList [(2, DictValue (M.singleton 1 (-1)) 1)]
                , slackVars = [2]
                , artificialVars = []
                , objectiveVar = 3
                }
            outcome = runIdentity $ runNoLoggingT $ optimizeFeasibleSystem unboundedObjective feasible
        evaluate (length (show outcome)) `shouldThrow` rejection

      it "accepts a variable that is in no constraint and has none of the allocated ids" $ do
        -- x7 can take any non-negative value.
        maxFree <- optimizeOver [LEQ x1 5] (Max (M.singleton 7 1))
        maxFree `shouldBe` Just Unbounded
        minFree <- optimizeOver [LEQ x1 5] (Min (M.singleton 7 1))
        minFree `shouldBe` Just (Optimal M.empty)
        mixed <- optimizeOver [LEQ x1 5] (Max (M.fromList [(1, 1), (7, -1)]))
        mixed `shouldBe` Just (Optimal (M.fromList [(1, 5)]))

    it "reports an unbounded objective through twoPhaseSimplex" $ do
      actual <- runNoLoggingT $ twoPhaseSimplex bothNonNegative [unboundedObjective] [constraint]
      case actual of
        SimplexResult (Just _) [ObjectiveResult _ Unbounded] _ _ -> pure ()
        result -> expectationFailure $ "Expected a feasible system with an unbounded objective, got " ++ show result

    it "still returns the optimum when the objective only uses constrained variables" $ do
      actual <- runNoLoggingT $ twoPhaseSimplex bothNonNegative [Max (M.singleton 1 1)] [constraint]
      case actual of
        SimplexResult (Just _) [ObjectiveResult _ (Optimal varVals)] _ _ ->
          M.lookup 1 varVals `shouldBe` Just 1
        result -> expectationFailure $ "Expected the optimum x₁ = 1, got " ++ show result

    it "reserves a variable that only appears in a later objective" $ do
      let objectives = [Max (M.singleton 1 1), unboundedObjective]
      actual <- runNoLoggingT $ twoPhaseSimplex bothNonNegative objectives [constraint]
      case actual of
        SimplexResult (Just _) [ObjectiveResult _ firstOutcome, ObjectiveResult _ secondOutcome] _ _ -> do
          case firstOutcome of
            Optimal varVals -> M.findWithDefault 0 1 varVals `shouldBe` 1
            Unbounded -> expectationFailure "The constraint bounds the first objective"
          secondOutcome `shouldBe` Unbounded
        result -> expectationFailure $ "Expected an optimum then unboundedness, got " ++ show result

    it "allocates slack ids above the ids passed to findFeasibleSolutionReserving" $ do
      mfs <- runNoLoggingT $ findFeasibleSolutionReserving (Set.singleton 5) [constraint]
      case mfs of
        Just feasible -> feasible.slackVars `shouldSatisfy` (\vars -> not (null vars) && all (> 5) vars)
        Nothing -> expectationFailure "A single constraint x₁ <= 1 is feasible"

  describe "the transforms and original variables of a SimplexResult" $ do
    let x1 = M.singleton 1 1
        x2 = M.singleton 2 1
        sumBoth = M.fromList [(1, 1), (2, 1)]
        domains = VarDomainMap . M.fromList
        -- 'optimizeFurther', without log output.
        runFurther ::
          SimplexResult -> ObjectiveFunction -> IO (Either FurtherObjectiveError (Maybe OptimisationOutcome))
        runFurther result furtherObjective = runNoLoggingT $ optimizeFurther result furtherObjective
        -- The three steps of 'optimizeFurther' without its check, to pin what the check is for.
        withoutCheck :: SimplexResult -> ObjectiveFunction -> IO (Maybe OptimisationOutcome)
        withoutCheck result furtherObjective =
          runNoLoggingT $
            traverse
              ( \feasibleSystem -> do
                  let transformedObjective = foldr applyTransformToObjective furtherObjective result.transforms
                  outcome <- optimizeFeasibleSystem transformedObjective feasibleSystem
                  pure $ postprocess result.originalVars result.transforms outcome
              )
              result.feasibleSystem
        everyKindDomains = domains [(2, boundedRange 1 4), (3, boundedRange 2 2), (4, boundedRange 0 9), (5, nonNegative)]
        everyKindObjectives = [Max sumBoth, Min (M.singleton 4 1)]
        everyKindConstraints =
          [ LEQ (M.fromList [(1, 1), (2, 1), (3, 1), (4, 1), (5, 1)]) 12
          , GEQ (M.fromList [(1, 1), (5, -1)]) (-3)
          ]

    it "are what preprocess and collectAllVars give" $ do
      -- x1 is unbounded, x2 is in [1, 4], x3 is fixed at 2, x4 is in [0, 9], x5 >= 0.
      let vars = collectAllVars everyKindObjectives everyKindConstraints
          (_, _, transforms) = preprocess vars everyKindObjectives everyKindDomains everyKindConstraints
      result <- solveWith everyKindDomains everyKindObjectives everyKindConstraints
      result.feasibleSystem `shouldSatisfy` isJust
      result.originalVars `shouldBe` vars
      result.transforms `shouldBe` transforms
      result.originalVars `shouldBe` Set.fromList [1, 2, 3, 4, 5]
      result.transforms `shouldBe` [Split 1 7 8, Shift 2 6 1, AddUpperBound 2 4, Fix 3 2, AddUpperBound 4 9]

    it "are filled in when phase one finds the problem infeasible" $ do
      -- x1 >= 2 and x1 <= 1. x2 is in the objective only.
      result <- solveWith (domains [(1, lowerBoundOnly 2), (2, nonNegative)]) [Max sumBoth] [LEQ x1 1]
      result `shouldBe` SimplexResult Nothing [] [Shift 1 3 2] (Set.fromList [1, 2])

    it "are filled in when a fixed value contradicts a constraint" $ do
      -- x2 = 7 and x2 <= 5.
      result <- solveWith (domains [(2, boundedRange 7 7)]) [Max x2] [LEQ x2 5]
      result `shouldBe` SimplexResult Nothing [] [Fix 2 7] (Set.singleton 2)

    describe "optimizeFurther gives a further objective what twoPhaseSimplex gives for it" $ do
      mapM_
        ( \(name, domainMap, constraints, firstObjectives, furtherObjective, expected) ->
            it name $ do
              first <- solveWith domainMap firstObjectives constraints
              both <- solveWith domainMap (firstObjectives ++ [furtherObjective]) constraints
              further <- runFurther first furtherObjective
              further `shouldBe` Right expected
              map (.outcome) both.objectiveResults
                `shouldBe` map (.outcome) first.objectiveResults ++ maybe [] pure expected
        )
        [
          ( "with no transform"
          , domains [(1, nonNegative), (2, nonNegative)]
          , [LEQ sumBoth 4, LEQ x1 3]
          , [Max x1]
          , Max x2
          , Just (Optimal (M.fromList [(2, 4)]))
          )
        ,
          ( "with an upper bound"
          , domains [(1, boundedRange 0 3), (2, nonNegative)]
          , [LEQ sumBoth 4]
          , [Max x1]
          , Max (M.fromList [(1, 1), (2, 2)])
          , Just (Optimal (M.fromList [(2, 4)]))
          )
        ,
          ( "with shifted variables"
          , domains [(1, lowerBoundOnly 1), (2, lowerBoundOnly (-2))]
          , [LEQ sumBoth 4]
          , [Max x1]
          , Min (M.fromList [(1, 1), (2, 3)])
          , Just (Optimal (M.fromList [(1, 1), (2, -2)]))
          )
        ,
          ( "with a shifted variable that has an upper bound"
          , domains [(1, boundedRange 1 3), (2, nonNegative)]
          , [LEQ sumBoth 5]
          , [Min x2]
          , Max (M.fromList [(1, -1), (2, 1)])
          , Just (Optimal (M.fromList [(1, 1), (2, 4)]))
          )
        ,
          ( "with split variables"
          , domains []
          , [LEQ sumBoth 5, LEQ (M.fromList [(1, 1), (2, -1)]) 1]
          , [Max x1]
          , Max (M.fromList [(1, 2), (2, 1)])
          , Just (Optimal (M.fromList [(1, 3), (2, 2)]))
          )
        ,
          ( "with a split variable that has an upper bound"
          , domains [(1, upperBoundOnly 3), (2, nonNegative)]
          , [GEQ (M.fromList [(1, 1), (2, -1)]) (-4)]
          , [Max x1]
          , Max x2
          , Just (Optimal (M.fromList [(1, 3), (2, 7)]))
          )
        ,
          ( "with a fixed variable"
          , domains [(1, nonNegative), (2, boundedRange 2 2)]
          , [LEQ sumBoth 5]
          , [Max x1]
          , Max x2
          , Just (Optimal (M.fromList [(2, 2)]))
          )
        ,
          ( "with every kind of transform at once"
          , everyKindDomains
          , everyKindConstraints
          , everyKindObjectives
          , Min (M.fromList [(1, 1), (2, -1), (3, 5), (4, 0), (5, 2)])
          , Just (Optimal (M.fromList [(1, -3), (2, 4), (3, 2)]))
          )
        ,
          ( "when the further objective is unbounded"
          , domains []
          , [LEQ sumBoth 5, LEQ (M.fromList [(1, 1), (2, -1)]) 1]
          , [Max x1]
          , Min x1
          , Just Unbounded
          )
        ,
          ( "when the first call had no objective"
          , domains [(1, lowerBoundOnly 2)]
          , [LEQ x1 5]
          , []
          , Min x1
          , Just (Optimal (M.fromList [(1, 2)]))
          )
        ,
          ( "when the further objective has coefficient zero on a shifted variable"
          , domains [(1, lowerBoundOnly 2), (2, lowerBoundOnly 1)]
          , [LEQ sumBoth 6]
          , [Max x1]
          , Max (M.fromList [(1, 0), (2, 1)])
          , Just (Optimal (M.fromList [(1, 2), (2, 4)]))
          )
        ,
          ( "when the problem is infeasible"
          , domains [(1, lowerBoundOnly 2)]
          , [LEQ x1 1]
          , [Max x1]
          , Min x1
          , Nothing
          )
        ]

    describe "a further objective that mentions a variable the problem never had" $ do
      -- x1 >= 2 and x1 <= 5. The shifted x1 takes id 2, the slack variable id 3
      -- and the objective variable id 4.
      let solveShifted = solveWith (domains [(1, lowerBoundOnly 2)]) [Max x1] [LEQ x1 5]
          notOriginal = Left . NotOriginalVars . Set.fromList
          rejection =
            errorCall
              "optimizeFeasibleSystem: The objective has a nonzero coefficient on a variable id that the feasible system uses for a slack, artificial or objective variable. Build the feasible system with findFeasibleSolutionReserving, reserving the objective's variables."

      it "is rejected by optimizeFurther, whatever its id" $ do
        -- Id 2 is the shifted x1, 3 the slack variable, 4 the objective variable,
        -- and 9 is used for nothing.
        first <- solveShifted
        rejected <-
          mapM
            (runFurther first)
            [Max sumBoth, Max (M.fromList [(1, 1), (3, -1)]), Min (M.singleton 4 1), Max (M.singleton 9 1)]
        rejected `shouldBe` [notOriginal [2], notOriginal [3], notOriginal [4], notOriginal [9]]

      it "is rejected when its coefficient is 0" $ do
        first <- solveShifted
        rejected <- mapM (runFurther first) [Max (M.fromList [(1, 1), (2, 0)]), Min (M.singleton 9 0)]
        rejected `shouldBe` [notOriginal [2], notOriginal [9]]

      it "is reported with every other such variable, and with no variable of the problem" $ do
        first <- solveShifted
        rejected <- runFurther first (Min (M.fromList [(1, 1), (2, 0), (4, 3), (9, -1)]))
        rejected `shouldBe` notOriginal [2, 4, 9]

      it "is rejected when the problem is infeasible, where another objective gets no outcome" $ do
        -- x1 >= 2 and x1 <= 1.
        first <- solveWith (domains [(1, lowerBoundOnly 2)]) [Max x1] [LEQ x1 1]
        first.feasibleSystem `shouldBe` Nothing
        rejected <- runFurther first (Max sumBoth)
        rejected `shouldBe` notOriginal [2]
        noOutcome <- mapM (runFurther first) [Min x1, Max (M.singleton 1 0), Max M.empty]
        noOutcome `shouldBe` [Right Nothing, Right Nothing, Right Nothing]

      it "is the only reason for a rejection: an objective over the variables of the problem is optimised" $ do
        -- Among them a key with coefficient 0 on a variable of the problem, and no key at all.
        first <- solveShifted
        accepted <- mapM (runFurther first) [Min x1, Max (M.singleton 1 0), Max M.empty]
        accepted `shouldBe` replicate 3 (Right (Just (Optimal (M.fromList [(1, 2)]))))

      it "is a variable of the problem once the first call mentions it, even with coefficient 0" $ do
        -- x2 is in no constraint. The first objective declares it with coefficient 0
        -- and the domain map bounds it, so the shifted x1 takes id 3 and not 2.
        let declaring = domains [(1, lowerBoundOnly 2), (2, boundedRange 0 4)]
            firstObjective = Max (M.fromList [(1, 1), (2, 0)])
        first <- solveWith declaring [firstObjective] [LEQ x1 5]
        first.originalVars `shouldBe` Set.fromList [1, 2]
        first.transforms `shouldBe` [Shift 1 3 2, AddUpperBound 2 4]
        let expected = Optimal (M.fromList [(1, 5), (2, 4)])
        further <- runFurther first (Max sumBoth)
        further `shouldBe` Right (Just expected)
        both <- solveWith declaring [firstObjective, Max sumBoth] [LEQ x1 5]
        map (.outcome) both.objectiveResults `shouldBe` map (.outcome) first.objectiveResults ++ [expected]

      it "is not made a variable of the problem by the domain map alone" $ do
        -- x2 has a domain, but no objective and no constraint of the first call mentions it.
        first <- solveWith (domains [(1, lowerBoundOnly 2), (2, boundedRange 0 4)]) [Max x1] [LEQ x1 5]
        first.originalVars `shouldBe` Set.singleton 1
        rejected <- runFurther first (Max sumBoth)
        rejected `shouldBe` notOriginal [2]

      it "without the check, is a non-negative variable in no constraint when its id is used for nothing else" $ do
        first <- solveShifted
        first.transforms `shouldBe` [Shift 1 2 2]
        fmap (\feasible -> (feasible.slackVars, feasible.objectiveVar)) first.feasibleSystem `shouldBe` Just ([3], 4)
        bounded <- withoutCheck first (Max (M.fromList [(1, 1), (9, -1)]))
        bounded `shouldBe` Just (Optimal (M.fromList [(1, 5)]))
        unboundedAbove <- withoutCheck first (Max (M.singleton 9 1))
        unboundedAbove `shouldBe` Just Unbounded
        -- x9 is 0 at the optimum. It is no variable of the problem, so it is not reported.
        atZero <- withoutCheck first (Min (M.singleton 9 1))
        atZero `shouldBe` Just (Optimal (M.fromList [(1, 2)]))

      it "without the check, is rejected by phase two when its id is the slack or the objective variable's" $ do
        first <- solveShifted
        withoutCheck first (Max (M.fromList [(1, 1), (3, -1)])) `shouldThrow` rejection
        withoutCheck first (Max (M.fromList [(1, 1), (4, -1)])) `shouldThrow` rejection
