-- |
-- Module      : Linear.Simplex.Simplex.TwoPhase
-- Description : Implements the twoPhaseSimplex method
-- Copyright   : (c) Junaid Rasheed, 2020-2023
-- License     : BSD-3
-- Maintainer  : jrasheed178@gmail.com
-- Stability   : experimental
--
-- | Module implementing the two-phase simplex method.
-- 'findFeasibleSolution' performs phase one of the two-phase simplex method.
-- 'optimizeFeasibleSystem' performs phase two of the two-phase simplex method.
-- 'twoPhaseSimplex' performs both phases of the two-phase simplex method.
-- 'twoPhaseSimplex' supports variable domains via its 'VarDomainMap' argument.
module Linear.Simplex.Solver.TwoPhase
  ( findFeasibleSolution
  , findFeasibleSolutionReserving
  , optimizeFeasibleSystem
  , twoPhaseSimplex
  , optimizeFurther
  , collectAllVars
  , computeObjective
  -- The steps of 'optimizeFurther', for a caller who writes a variant of it
  , applyTransformToObjective
  , postprocess
  -- Internal functions exported for testing
  , preprocess
  , generateTransform
  , getTransform
  , applyTransforms
  , applyTransform
  , applyTransformToConstraints
  , applyShiftToObjective
  , applyShiftToConstraint
  , applySplitToObjective
  , applySplitToConstraint
  , shiftVarInMap
  , splitVarInMap
  , unapplyTransformsToVarMap
  , unapplyTransformToVarMap
  , pivot
  ) where

import Prelude hiding (EQ)

import Control.Monad.Logger (LogLevel (LevelDebug, LevelError, LevelInfo), MonadLogger)
import Data.List (mapAccumL)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
import Linear.Simplex.Prettify
  ( prettyShowDict
  , prettyShowObjectiveFunction
  , prettyShowRational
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
  , SimplexNum
  , SimplexResult (..)
  , Tableau
  , TableauRow (..)
  , Var
  , VarDomain (..)
  , VarDomainMap (..)
  , VarLitMap
  , VarLitMapSum
  , VarTransform (..)
  , unbounded
  )
import Linear.Simplex.Util
  ( combineVarLitMapSums
  , foldVarLitMap
  , isMax
  , logMsg
  , showT
  , simplifySystem
  , tableauInDictionaryForm
  )

-- | Find a feasible solution for the given system of 'PolyConstraint's.
--  No variable ids are reserved beyond those appearing in the constraints.
--  To optimise an objective that may mention a variable outside the constraints,
--  use 'findFeasibleSolutionReserving' instead.
findFeasibleSolution :: (MonadLogger m) => [PolyConstraint] -> m (Maybe FeasibleSystem)
findFeasibleSolution = findFeasibleSolutionReserving Set.empty

-- | Is the given 'PolyConstraint' constant, i.e. does it involve no variable at all?
--  A constant constraint has only zero coefficients on its left-hand side (an
--  empty left-hand side included), so it is either a tautology like 0 <= 1 or a
--  contradiction like 0 <= -1.
isConstantConstraint :: PolyConstraint -> Bool
isConstantConstraint constraint = all (== 0) (M.elems constraint.lhs)

-- | Can the given constant constraint never hold?
isContradiction :: PolyConstraint -> Bool
isContradiction (LEQ _ r) = 0 > r
isContradiction (GEQ _ r) = 0 < r
isContradiction (EQ _ r) = 0 /= r

-- | The constant constraints of the given system that cannot hold for any
--  variable assignment.
contradictingConstantConstraints :: [PolyConstraint] -> [PolyConstraint]
contradictingConstantConstraints =
  filter isContradiction . filter isConstantConstraint . simplifySystem

-- | Find a feasible solution for the given system of 'PolyConstraint's by performing the first phase of the two-phase simplex method
--  Variable ids in the 'PolyConstraint' are natural numbers, 0 included.
--  Slack and artificial variables are allocated above every variable in the given reserved set as well as every variable
--  in the constraints, so a variable that only appears in an objective function never shares an id with them.
--  If the system is infeasible, return 'Nothing'
--  Otherwise, return the feasible system in 'Dict' as well as a list of slack variables, a list artificial variables, and the objective variable.
findFeasibleSolutionReserving :: (MonadLogger m) => Set Var -> [PolyConstraint] -> m (Maybe FeasibleSystem)
findFeasibleSolutionReserving reservedVars unsimplifiedSystem = case contradictingConstantConstraints unsimplifiedSystem of
  contradicting : _ -> do
    logMsg LevelInfo $
      "findFeasibleSolution: Constant constraint "
        <> showT contradicting
        <> " cannot hold for any variable assignment, thus original system is infeasible"
    pure Nothing
  [] -> runPhaseOne reservedVars unsimplifiedSystem

-- | Perform phase one for a system whose constant constraints have been decided
--  by 'findFeasibleSolutionReserving'. Slack and artificial ids are allocated above
--  every reserved id and every constraint variable.
runPhaseOne :: (MonadLogger m) => Set Var -> [PolyConstraint] -> m (Maybe FeasibleSystem)
runPhaseOne reservedVars unsimplifiedSystem = do
  logMsg LevelInfo $
    "findFeasibleSolution: Looking for a solution for "
      <> showT (length variableConstraints)
      <> " constraints"
  logMsg LevelDebug $ "findFeasibleSolution: Constraints " <> showT variableConstraints
  if null artificialVars -- No artificial vars, we have a feasible system
    then do
      logMsg LevelInfo "findFeasibleSolution: Feasible solution found with no artificial vars"
      pure . Just $ FeasibleSystem systemWithBasicVarsAsDictionary slackVars artificialVars objectiveVar
    else do
      logMsg LevelInfo $
        "findFeasibleSolution: Needed to create "
          <> showT (length artificialVars)
          <> " artificial vars for "
          <> showT (length systemWithBasicVars)
          <> " rows"
      logMsg LevelDebug $ "findFeasibleSolution: System in tableau form " <> showT systemWithBasicVars
      -- The phase-one objective is an ordinary row of the dictionary, which
      -- 'simplexPivot' expects to be present already.
      let phase1System = M.insert objectiveVar artificialObjectiveRow systemWithBasicVarsAsDictionary
      mPhase1Dict <- simplexPivot 1 objectiveVar phase1System
      case mPhase1Dict of
        Just phase1Dict -> do
          logMsg LevelDebug $
            "findFeasibleSolution: System after pivoting (in Dict form, objective row included):\n"
              <> Text.pack (prettyShowDict phase1Dict)
          let eliminateArtificialVarsFromPhase1Tableau =
                M.map
                  ( \DictValue {..} ->
                      DictValue
                        { varMapSum = M.withoutKeys varMapSum artificialVarSet
                        , ..
                        }
                  )
                  phase1Dict
          -- 'simplexPivot' returns the objective row it was given, and the 'M.map'
          -- above preserves keys, so the objective row is guaranteed to be present here.
          let row =
                fromMaybe
                  (error "findFeasibleSolution: objective row missing after phase one")
                  (M.lookup objectiveVar eliminateArtificialVarsFromPhase1Tableau)
          if row.constant == 0
            then do
              logMsg LevelInfo $
                "findFeasibleSolution: Objective RHS is zero after pivoting, thus original tableau is feasible"
              logMsg LevelDebug $
                "findFeasibleSolution: Feasible system (in Dict form):\n"
                  <> Text.pack (prettyShowDict eliminateArtificialVarsFromPhase1Tableau)
              pure . Just $
                FeasibleSystem
                  { dict = removeArtificialBasics phase1Dict
                  , slackVars = slackVars
                  , artificialVars = artificialVars
                  , objectiveVar = objectiveVar
                  }
            else
              if row.constant < 0
                then do
                  logMsg LevelInfo $
                    "findFeasibleSolution: Objective RHS not zero after phase 1, thus original tableau is infeasible"
                  logMsg LevelDebug $
                    "findFeasibleSolution: System without artificial vars (in Dict form):\n"
                      <> Text.pack (prettyShowDict eliminateArtificialVarsFromPhase1Tableau)
                  pure Nothing
                else do
                  let errMsg =
                        "findFeasibleSolution: Objective RHS is positive after pivoting. This should be impossible. System without artificial vars (in Dict form) "
                          <> show eliminateArtificialVarsFromPhase1Tableau
                  logMsg LevelError $ Text.pack errMsg
                  error errMsg
        Nothing -> do
          -- The phase-one objective is minus a sum of non-negative artificial
          -- variables, so it is at most zero and cannot be unbounded.
          let errMsg =
                "findFeasibleSolution: Objective is unbounded in phase one. This should be impossible. System that could not be pivoted (in Dict form) "
                  <> show phase1System
          logMsg LevelError $ Text.pack errMsg
          error errMsg
  where
    -- Called only after the phase-one optimum has been verified to be zero.
    -- A remaining artificial basic must stay zero in the original problem.
    -- Pivot it out on any nonzero non-artificial coefficient, of either sign:
    -- its zero constant makes the pivot degenerate and preserves feasibility.
    -- A row with no such coefficient is redundant once artificials are zero.
    removeArtificialBasics :: Dict -> Dict
    removeArtificialBasics dictionary =
      M.map (\row -> row {varMapSum = M.withoutKeys row.varMapSum artificialVarSet}) $
        foldl removeBasic dictionary artificialVars
      where
        removeBasic dict artificialVar =
          case M.lookup artificialVar dict of
            Nothing -> dict
            Just row
              | row.constant /= 0 -> error "removeArtificialBasics: artificial basic variable is nonzero"
              | otherwise ->
                  case M.lookupMin (M.filter (/= 0) (M.withoutKeys row.varMapSum artificialVarSet)) of
                    Nothing -> M.delete artificialVar dict
                    Just (enteringVar, _) -> pivot artificialVar enteringVar dict

    system = simplifySystem unsimplifiedSystem

    -- Constant tautologies are dropped: they constrain nothing, and keeping
    -- them would leave slack variables for rows without any variable.
    variableConstraints :: [PolyConstraint]
    variableConstraints = filter (not . isConstantConstraint) system

    -- Slack and artificial variables are allocated from 'maxVar' upwards, so 'maxVar' must be at least
    -- every variable id in the system, including the reserved ids that may only occur in an objective.
    -- The ids are collected from the system as given, not from 'variableConstraints': a variable
    -- that only occurs in a dropped constant constraint is still a variable of the caller's, and
    -- must not share an id with a slack, artificial or objective variable.
    maxVar = fromMaybe 0 $ Set.lookupMax $ reservedVars <> collectAllVars [] unsimplifiedSystem

    (systemWithSlackVars, slackVars) = systemInStandardForm variableConstraints maxVar

    maxVarWithSlackVars = if null slackVars then maxVar else maximum slackVars

    (systemWithBasicVars, artificialVars) = systemWithArtificialVars systemWithSlackVars maxVarWithSlackVars

    artificialVarSet = Set.fromList artificialVars

    finalMaxVar = if null artificialVars then maxVarWithSlackVars else maximum artificialVars

    systemWithBasicVarsAsDictionary = tableauInDictionaryForm systemWithBasicVars

    artificialObjectiveRow = createArtificialObjectiveRow systemWithBasicVarsAsDictionary artificialVars

    objectiveVar = finalMaxVar + 1

    -- Convert a system of 'PolyConstraint's to standard form; a system of only equations ('EQ').
    -- Add slack vars where necessary.
    -- This may give you an infeasible system if slack vars are negative when original variables are zero.
    -- If a constraint is already EQ, set the basic var to Nothing.
    -- Final system is a list of equalities for the given system.
    -- To be feasible, all vars must be >= 0.
    -- Slack vars are allocated in constraint order from the id above 'maxSystemVar'.
    -- They are returned in reverse creation order, which is the order the
    -- 'FeasibleSystem' field exposes.
    systemInStandardForm :: [PolyConstraint] -> Var -> ([(Maybe Var, PolyConstraint)], [Var])
    systemInStandardForm constraints maxSystemVar = (equations, reverse slackVarsInCreationOrder)
      where
        (_, equations) = mapAccumL toStandardEquation maxSystemVar constraints

        -- The basic var of a slack row is its slack var, so the equations carry
        -- the slack vars in creation order.
        slackVarsInCreationOrder = [slackVar | (Just slackVar, _) <- equations]

        -- An equation needs no slack var and starts with no basic var.
        -- A slack var with coefficient 1 (LEQ) or -1 (GEQ) turns the constraint into an equation.
        toStandardEquation :: Var -> PolyConstraint -> (Var, (Maybe Var, PolyConstraint))
        toStandardEquation nextFreshId (EQ v r) = (nextFreshId, (Nothing, EQ v r))
        toStandardEquation nextFreshId (LEQ v r) = withSlackVar nextFreshId 1 v r
        toStandardEquation nextFreshId (GEQ v r) = withSlackVar nextFreshId (-1) v r

        withSlackVar :: Var -> SimplexNum -> VarLitMapSum -> SimplexNum -> (Var, (Maybe Var, PolyConstraint))
        withSlackVar nextFreshId coeff v r =
          let slackVar = nextFreshId + 1
          in  (slackVar, (Just slackVar, EQ (M.insert slackVar coeff v) r))

    -- Add artificial vars to a system of equations in standard form.
    -- One rule decides each row: an artificial var is needed when the row has no
    -- basic var, or when its basic var cannot be non-negative there, i.e. when
    -- r /= 0 and the basic coefficient has the opposite sign to r. (In standard
    -- form that coefficient is always 1 or -1, so the signum comparison never
    -- sees a zero.) The artificial gets coefficient 1 when r >= 0 and -1 when
    -- r < 0, so it can be basic and non-negative; the row is then keyed by the
    -- artificial instead of by the basic var.
    -- Artificials are allocated in constraint order, one id per row that needs
    -- one, and are returned in creation order.
    -- Final system will be a feasible artificial system.
    -- We keep track of artificial vars in the second item of the returned pair so they can be eliminated once phase 1 is complete.
    systemWithArtificialVars :: [(Maybe Var, PolyConstraint)] -> Var -> (Tableau, [Var])
    systemWithArtificialVars equations maxSystemVar =
      (M.fromList [(rowVar, row) | (rowVar, _, row) <- builtRows], [artificialVar | (_, Just artificialVar, _) <- builtRows])
      where
        (_, builtRows) = mapAccumL toTableauRow maxSystemVar equations

        -- One row of the tableau: the var it is keyed by, the artificial var it
        -- needed (if any), and the row itself.
        toTableauRow :: Var -> (Maybe Var, PolyConstraint) -> (Var, (Var, Maybe Var, TableauRow))
        toTableauRow nextFreshId (mBasicVar, EQ v r) = case mBasicVar of
          Nothing -> artificialRow nextFreshId v r
          Just basicVar -> case M.lookup basicVar v of
            Nothing ->
              error $
                "systemWithArtificialVars: basic variable "
                  <> show basicVar
                  <> " does not appear in its own row"
            Just basicVarCoeff
              | r /= 0 && signum basicVarCoeff /= signum r -> artificialRow nextFreshId v r
              | otherwise -> (nextFreshId, (basicVar, Nothing, TableauRow {lhs = v, rhs = r}))
        toTableauRow _ (_, constraint) =
          error $ "systemWithArtificialVars: expected only equations, got " <> show constraint

        artificialRow :: Var -> VarLitMapSum -> SimplexNum -> (Var, (Var, Maybe Var, TableauRow))
        artificialRow nextFreshId v r =
          ( artificialVar
          , (artificialVar, Just artificialVar, TableauRow {lhs = M.insert artificialVar coeff v, rhs = r})
          )
          where
            artificialVar = nextFreshId + 1
            coeff = if r >= 0 then 1 else -1

    -- \| Takes a 'Dict' and a '[Var]' as input and returns the phase-one
    -- objective row, to be inserted into that 'Dict' under 'objectiveVar'.
    -- The 'Dict' represents the tableau of a linear program with artificial
    -- variables, and '[Var]' represents the artificial variables.

    -- The function first filters out the rows of the tableau that correspond
    -- to the artificial variables, and negates them. It then computes the sum
    -- of the negated rows, which is the objective row.
    createArtificialObjectiveRow :: Dict -> [Var] -> DictValue
    createArtificialObjectiveRow rows artificialVarsToRemove =
      DictValue
        { varMapSum = foldVarLitMap $ map (.varMapSum) negatedRowsWithoutArtificialVars
        , constant = sum $ map (.constant) negatedRowsWithoutArtificialVars
        }
      where
        -- Filter out non-artificial entries
        artificialVarsToRemoveSet = Set.fromList artificialVarsToRemove
        rowsToAdd = M.restrictKeys rows artificialVarsToRemoveSet
        -- Negate rows, discard keys and artificial vars since the pivot objective does not care about them
        negatedRowsWithoutArtificialVars =
          map
            ( \(_, DictValue {..}) ->
                DictValue
                  { varMapSum = M.map negate $ M.withoutKeys varMapSum artificialVarsToRemoveSet
                  , constant = negate constant
                  }
            )
            $ M.toList rowsToAdd

-- | Optimize a feasible system by performing the second phase of the two-phase simplex method.
--  We first pass an 'ObjectiveFunction'.
--  Then, the feasible system in 'Dict' form as well as a list of slack variables, a list artificial variables, and the objective variable.
--  Returns 'Optimal' with variable values if an optimal solution is found, or 'Unbounded' if the objective is unbounded.
--  The variable values do not include the objective value: use 'computeObjective' for that.
--  Calls 'error' if the objective has a nonzero coefficient on a slack, artificial or objective variable id of the feasible system.
--  That happens when a variable of the objective is in no constraint and phase one did not reserve its id:
--  build the feasible system with 'findFeasibleSolutionReserving', passing the objective's variables.
--  A key with coefficient 0 is accepted on any id.
optimizeFeasibleSystem :: (MonadLogger m) => ObjectiveFunction -> FeasibleSystem -> m OptimisationOutcome
optimizeFeasibleSystem objFunction (FeasibleSystem {dict = phase1Dict, ..})
  | not (M.null clashingTerms) = do
      let errMsg =
            "optimizeFeasibleSystem: The objective mentions a variable id that the feasible system uses for a slack, artificial or objective variable. Build the feasible system with findFeasibleSolutionReserving, reserving the objective's variables."
      logMsg LevelError $ Text.pack errMsg <> " Clashing variable ids: " <> showT (M.keys clashingTerms)
      error errMsg
  | otherwise = do
      logMsg LevelInfo $
        "optimizeFeasibleSystem: Optimizing with objective " <> Text.pack (prettyShowObjectiveFunction objFunction)
      logMsg LevelDebug $
        "optimizeFeasibleSystem: Feasible system (in Dict form):\n" <> Text.pack (prettyShowDict phase1Dict)
      logMsg LevelDebug "optimizeFeasibleSystem: Pivoting with the back-substituted objective row"
      mResult <- simplexPivot 1 objectiveVar (M.insert objectiveVar phase2ObjectiveRow phase1Dict)
      case mResult of
        Nothing -> do
          logMsg LevelInfo "optimizeFeasibleSystem: Objective is unbounded (ratio test failed)"
          pure Unbounded
        Just resultDict -> do
          let result = displayResults resultDict
          logMsg LevelInfo $ "optimizeFeasibleSystem: Found optimal solution: " <> showT result
          pure result
  where
    -- The terms of the objective, with a nonzero coefficient, on ids that
    -- phase one allocated for its own slack, artificial and objective
    -- variables. Such an id does not name a variable of the caller's in the
    -- feasible system, so an objective that uses one cannot be optimised over
    -- it. 'findFeasibleSolutionReserving' keeps the allocated ids off the
    -- objective's variables. A term with coefficient 0 is left out: it adds
    -- nothing to the objective row, whatever its variable.
    clashingTerms :: VarLitMapSum
    clashingTerms =
      M.filter (/= 0) $
        M.restrictKeys objFunction.objective (Set.fromList (objectiveVar : slackVars ++ artificialVars))

    -- Extract basic-variable values directly from the final dictionary.
    -- Omit the slack and artificial variables and the objective row: the map
    -- holds variable values only, and 'computeObjective' gives the objective
    -- value.
    displayResults :: Dict -> OptimisationOutcome
    displayResults resultDict = Optimal $ M.map (.constant) originalRows
      where
        originalRows = M.withoutKeys resultDict excludedVars

        excludedVars = Set.fromList (objectiveVar : slackVars ++ artificialVars)

    -- \| The phase-two objective, as a row of the phase-one 'Dict'.
    --
    -- The objective is first sign-normalised for the direction of
    -- optimisation, then every variable that is basic in the phase-one dict is
    -- back-substituted out of it: a basic variable is replaced by the row that
    -- defines it, contributing its coefficients to the constant term and to the
    -- remaining non-basic variables. A variable that is not basic contributes
    -- itself, so when no objective variable is basic every lookup misses and the
    -- row is the sign-normalised objective with a zero constant.
    phase2ObjectiveRow :: DictValue
    phase2ObjectiveRow = M.foldrWithKey substitute (DictValue M.empty 0) signedObjective
      where
        signedObjective = if isMax objFunction then objFunction.objective else M.map negate objFunction.objective

        -- Replace one objective term 'coeff * var' by its contribution to the
        -- objective row.
        substitute var coeff (DictValue accVarMapSum accConstant) =
          case M.lookup var phase1Dict of
            Nothing ->
              DictValue
                { varMapSum = M.insertWith (+) var coeff accVarMapSum
                , constant = accConstant
                }
            Just row ->
              DictValue
                { varMapSum = M.unionWith (+) accVarMapSum (M.map (* coeff) row.varMapSum)
                , constant = accConstant + coeff * row.constant
                }

-- | Perform the two phase simplex method with variable domain information.
-- Variables not in the VarDomainMap are assumed to be Unbounded (no lower bound).
-- This function applies necessary transformations before solving and unapplies them after.
-- The returned SimplexResult contains:
--   * The feasible system (Nothing if infeasible)
--   * Results for each objective function (empty if infeasible)
--   * The transforms that were applied, and the variables of the system as given.
--     With these two, 'optimizeFurther' optimises a further objective over the
--     feasible system, without solving again.
twoPhaseSimplex ::
  (MonadLogger m) => VarDomainMap -> [ObjectiveFunction] -> [PolyConstraint] -> m SimplexResult
twoPhaseSimplex domainMap objFunctions constraints = do
  logMsg LevelInfo $
    "twoPhaseSimplex: Solving system with "
      <> showT (length objFunctions)
      <> " objectives and "
      <> showT (length constraints)
      <> " constraints"
  logMsg LevelDebug $
    "twoPhaseSimplex: Solving system with domain map " <> showT domainMap
  -- Collect original variables before any transformations. They are needed both
  -- to generate the transforms and to filter the results afterwards, so they are
  -- collected once here and handed to 'preprocess'. They are returned in the
  -- result with the transforms, for a caller who optimises a further objective.
  let originalVars = collectAllVars objFunctions constraints
  let (transformedObjs, transformedConstraints, transforms) = preprocess originalVars objFunctions domainMap constraints
  logMsg LevelInfo $
    "twoPhaseSimplex: Applied " <> showT (length transforms) <> " variable transforms"
  logMsg LevelDebug $
    "twoPhaseSimplex: Applied transforms "
      <> showT transforms
      <> "; Transformed objectives: "
      <> showT transformedObjs
      <> "; Transformed constraints: "
      <> showT transformedConstraints
  -- Reserve every variable that appears in an objective, including variables that
  -- appear in no constraint and variables introduced by the transforms, so the
  -- slack and artificial ids allocated in phase one cannot collide with them.
  -- A fixed variable is substituted out of both the objectives and the
  -- constraints, but its id still belongs to an original decision variable, so
  -- reserve that too and keep it out of the slack ids.
  let objectiveVars = Set.unions $ map (M.keysSet . (.objective)) transformedObjs
      fixedVars = Set.fromList [fixedVar | Fix fixedVar _ <- transforms]
  mFeasibleSystem <- findFeasibleSolutionReserving (objectiveVars <> fixedVars) transformedConstraints
  case mFeasibleSystem of
    Nothing -> do
      logMsg LevelInfo "twoPhaseSimplex: No feasible solution found in phase 1"
      pure $ SimplexResult Nothing [] transforms originalVars
    Just feasibleSystem -> do
      logMsg LevelInfo "twoPhaseSimplex: Feasible system found for transformed system"
      logMsg LevelDebug $
        "twoPhaseSimplex: Feasible system (in Dict form):\n"
          <> Text.pack (prettyShowDict feasibleSystem.dict)
      objResults <- optimizeAllObjectives originalVars transforms feasibleSystem (zip objFunctions transformedObjs)
      logMsg LevelDebug $ "twoPhaseSimplex: All objective results: " <> showT objResults
      pure $ SimplexResult (Just feasibleSystem) objResults transforms originalVars

-- | Optimise a further objective over the feasible system of a 'SimplexResult' that
-- 'twoPhaseSimplex' returned, without solving the problem again.
-- The feasible system is in the transformed variables, so the objective is transformed
-- first and the outcome is mapped back to the variables of the problem as given.
-- Returns:
--
--   * @Left (NotOriginalVars vars)@ if the objective mentions a variable that is not in
--     the 'originalVars' of the result. @vars@ holds every such variable. A key with
--     coefficient 0 is a mention. Nothing is optimised, whether or not the problem is
--     feasible: such a variable has no transform, and its id may be one the solver gave
--     to a variable of its own, so the answer could be wrong.
--   * @Right Nothing@ if the problem is infeasible.
--   * @Right (Just outcome)@ otherwise. The outcome is the one 'twoPhaseSimplex' gives
--     for the objective when it is passed in the same call as the others.
--
-- A variable is in 'originalVars' when an objective or a constraint of the call of
-- 'twoPhaseSimplex' mentions it, even with coefficient 0.
--
-- The result has to be one that 'twoPhaseSimplex' returned. On any other
-- 'SimplexResult' the answer means nothing, and the function can call 'error',
-- as 'optimizeFeasibleSystem' does for an objective that clashes with its ids.
optimizeFurther ::
  (MonadLogger m) =>
  SimplexResult ->
  ObjectiveFunction ->
  m (Either FurtherObjectiveError (Maybe OptimisationOutcome))
optimizeFurther result objFunction
  | not (Set.null notOriginalVars) = do
      logMsg LevelInfo $
        "optimizeFurther: The objective mentions variables that are not variables of the problem: "
          <> showT (Set.toList notOriginalVars)
      pure . Left $ NotOriginalVars notOriginalVars
  | otherwise = case result.feasibleSystem of
      Nothing -> do
        logMsg LevelInfo "optimizeFurther: The problem is infeasible, there is no feasible system to optimise over"
        pure $ Right Nothing
      Just feasibleSystem -> do
        -- The order in which 'preprocess' applies the transforms.
        let transformedObj = foldr applyTransformToObjective objFunction result.transforms
        logMsg LevelDebug $ "optimizeFurther: Transformed objective: " <> showT transformedObj
        outcome <- optimizeFeasibleSystem transformedObj feasibleSystem
        pure . Right . Just $ postprocess result.originalVars result.transforms outcome
  where
    -- The variables of the objective that the problem never had.
    notOriginalVars :: Set Var
    notOriginalVars = M.keysSet (M.withoutKeys objFunction.objective result.originalVars)

-- | Optimize all objective functions over the given feasible system.
-- Returns a list of ObjectiveResult, one for each objective function.
-- The originalVars set is used to filter the result to only include original decision variables.
optimizeAllObjectives ::
  (MonadLogger m) =>
  -- | Original decision variables
  Set.Set Var ->
  [VarTransform] ->
  FeasibleSystem ->
  -- | (original, transformed) objective pairs
  [(ObjectiveFunction, ObjectiveFunction)] ->
  m [ObjectiveResult]
optimizeAllObjectives originalVars transforms feasibleSystem objPairs =
  mapM optimizeOne objPairs
  where
    optimizeOne (origObj, transformedObj) = do
      outcome <- optimizeFeasibleSystem transformedObj feasibleSystem
      let postprocessedOutcome = postprocess originalVars transforms outcome
      pure $ ObjectiveResult origObj postprocessedOutcome

-- | Postprocess the optimisation outcome by unapplying variable transformations
-- and filtering to only include the original decision variables.
-- For Optimal outcomes, unapplies transforms to get variable values in original space.
-- For Unbounded outcomes, passes through unchanged.
postprocess :: Set.Set Var -> [VarTransform] -> OptimisationOutcome -> OptimisationOutcome
postprocess _originalVars _transforms Unbounded = Unbounded
postprocess originalVars transforms (Optimal varVals) =
  let -- Unapply transforms to get variable values in original space
      unappliedVarVals = unapplyTransformsToVarMap transforms varVals
      -- Filter to only include original decision variables
      filteredVarVals = M.restrictKeys unappliedVarVals originalVars
  in  Optimal filteredVarVals

-- | Compute the value of an objective function given variable values.
computeObjective :: ObjectiveFunction -> M.Map Var SimplexNum -> SimplexNum
computeObjective objFunction varVals =
  sum $ map (\(var, coeff) -> coeff * M.findWithDefault 0 var varVals) (M.toList objFunction.objective)

-- | Preprocess the system by applying variable transformations based on domain information.
-- The variables of the system are passed in already collected, because the caller
-- needs the same set for postprocessing.
-- Returns the transformed objectives, constraints, and the list of transforms applied.
preprocess ::
  -- | All variables of the system ('collectAllVars' of the objectives and constraints)
  Set Var ->
  [ObjectiveFunction] ->
  VarDomainMap ->
  [PolyConstraint] ->
  ([ObjectiveFunction], [PolyConstraint], [VarTransform])
preprocess allVars objFunctions (VarDomainMap domainMap) constraints =
  let -- Find the maximum variable to generate fresh variables
      maxVar = if Set.null allVars then 0 else Set.findMax allVars
      -- Generate transforms for each variable based on its domain
      -- Variables not in domainMap are treated as Unbounded
      (transforms, _) = foldr (generateTransform domainMap) ([], maxVar + 1) (Set.toList allVars)
      -- Each transform is applied to every objective and to the constraints once,
      -- in the same order.
      transformedObjs = map (\obj -> foldr applyTransformToObjective obj transforms) objFunctions
      transformedConstraints = foldr applyTransformToConstraints constraints transforms
  in  (transformedObjs, transformedConstraints, transforms)

-- | Collect all variables appearing in the objective functions and constraints
collectAllVars :: [ObjectiveFunction] -> [PolyConstraint] -> Set Var
collectAllVars objFunctions constraints =
  Set.unions $
    map (M.keysSet . (.objective)) objFunctions
      ++ map (M.keysSet . (.lhs)) constraints

-- | Generate a transform for a variable based on its domain.
-- Takes the domain map, the variable, and the current (transforms, nextFreshVar).
-- Returns updated (transforms, nextFreshVar).
generateTransform :: M.Map Var VarDomain -> Var -> ([VarTransform], Var) -> ([VarTransform], Var)
generateTransform domainMap var (transforms, nextFreshVar) =
  let domain = M.findWithDefault unbounded var domainMap
      (newTransforms, varOffset) = getTransform nextFreshVar var domain
  in  (newTransforms ++ transforms, nextFreshVar + varOffset)

-- | Determine what transforms are needed for a variable given its domain.
-- Returns a list of transforms and the number of fresh variables consumed.
getTransform :: Var -> Var -> VarDomain -> ([VarTransform], Var)
getTransform nextFreshVar var (Bounded mLower mUpper) = case (mLower, mUpper) of
  -- Coincident bounds make the variable a constant, so substitute it out before
  -- phase one. That consumes no fresh variable and adds no bound row.
  (Just l, Just u) | l == u -> ([Fix var l], 0)
  _ ->
    let -- An upper bound is a LEQ row on the variable, added before the lower bound
        -- is handled so that a Shift rewrites that row onto the fresh variable.
        upperTransforms = case mUpper of
          Nothing -> []
          Just u -> [AddUpperBound var u]
    in  case mLower of
          -- Unbounded below: split into posVar - negVar. The upper bound row stays
          -- on the original variable, which the Split then expresses as
          -- posVar - negVar.
          Nothing -> (Split var nextFreshVar (nextFreshVar + 1) : upperTransforms, 2)
          -- NonNegative: the bound is already implicit, no transform needed.
          Just 0 -> (upperTransforms, 0)
          -- Any nonzero lower bound is handled by a shift, so the bound becomes the
          -- implicit shiftedVar >= 0: an upper bound then stays a LEQ row, whose
          -- slack is feasible at the origin, and no artificial variable is needed.
          Just l -> (Shift var nextFreshVar l : upperTransforms, 1)

-- | Apply all transforms to the objective function and constraints.
-- Kept for tests; the solver applies the two halves separately.
applyTransforms :: [VarTransform] -> ObjectiveFunction -> [PolyConstraint] -> (ObjectiveFunction, [PolyConstraint])
applyTransforms transforms objFunction constraints =
  ( foldr applyTransformToObjective objFunction transforms
  , foldr applyTransformToConstraints constraints transforms
  )

-- | Apply a single transform to an objective function and a constraint list.
-- Kept for tests; the solver applies the two halves separately.
applyTransform :: VarTransform -> (ObjectiveFunction, [PolyConstraint]) -> (ObjectiveFunction, [PolyConstraint])
applyTransform transform (objFunction, constraints) =
  ( applyTransformToObjective transform objFunction
  , applyTransformToConstraints transform constraints
  )

-- | Apply a single transform to an objective function.
applyTransformToObjective :: VarTransform -> ObjectiveFunction -> ObjectiveFunction
applyTransformToObjective transform objFunction =
  case transform of
    -- AddUpperBound: only adds a constraint, the objective is untouched
    AddUpperBound {} -> objFunction
    -- Shift: originalVar = shiftedVar + shiftBy (where shiftBy /= 0)
    Shift origVar shiftedVar shiftBy ->
      applyShiftToObjective origVar shiftedVar shiftBy objFunction
    -- Split: originalVar = posVar - negVar
    Split origVar posVar negVar ->
      applySplitToObjective origVar posVar negVar objFunction
    -- Fix: the variable is a constant, so its objective term is a constant too.
    -- Callers evaluate 'computeObjective' on the unapplied value map, which has
    -- the fixed variable back in it, so the objective value stays correct.
    Fix fixedVar _ ->
      objFunction {objective = M.delete fixedVar objFunction.objective}

-- | Apply a single transform to the constraint list.
applyTransformToConstraints :: VarTransform -> [PolyConstraint] -> [PolyConstraint]
applyTransformToConstraints transform constraints =
  case transform of
    -- AddUpperBound: Add a LEQ constraint for the variable
    AddUpperBound v bound ->
      LEQ (M.singleton v 1) bound : constraints
    -- Shift: originalVar = shiftedVar + shiftBy (where shiftBy /= 0)
    -- Substitute: wherever we see originalVar, replace with shiftedVar
    -- and adjust the RHS by -coeff * shiftBy
    Shift origVar shiftedVar shiftBy ->
      map (applyShiftToConstraint origVar shiftedVar shiftBy) constraints
    -- Split: originalVar = posVar - negVar
    -- Substitute: wherever we see originalVar with coeff c,
    -- replace with posVar with coeff c and negVar with coeff -c
    Split origVar posVar negVar ->
      map (applySplitToConstraint origVar posVar negVar) constraints
    -- Fix: originalVar = value
    -- Substitute: wherever we see originalVar with coeff c, drop the term and
    -- subtract the constant c * value from the right-hand side. A constraint
    -- left with only zero coefficients is decided by the constant-constraint
    -- handling in phase one.
    Fix fixedVar value ->
      map (applyFixToConstraint fixedVar value) constraints

-- | Apply shift transformation to objective function.
-- originalVar = shiftedVar + shiftBy
-- So coefficient of originalVar becomes coefficient of shiftedVar.
-- The constant term changes but objectives don't have constants that affect optimization.
applyShiftToObjective :: Var -> Var -> SimplexNum -> ObjectiveFunction -> ObjectiveFunction
applyShiftToObjective origVar shiftedVar _shiftBy objFunction =
  objFunction {objective = fst $ shiftVarInMap origVar shiftedVar 0 objFunction.objective}

-- | Replace the left-hand side of a constraint, keeping its relation and right-hand side.
--  Record update syntax would be ambiguous: the field is shared with 'TableauRow'.
withLhs :: VarLitMapSum -> PolyConstraint -> PolyConstraint
withLhs newLhs (LEQ _ r) = LEQ newLhs r
withLhs newLhs (GEQ _ r) = GEQ newLhs r
withLhs newLhs (EQ _ r) = EQ newLhs r

-- | Replace the right-hand side of a constraint, keeping its relation and left-hand side.
--  Record update syntax would be ambiguous: the field is shared with 'TableauRow'.
withRhs :: SimplexNum -> PolyConstraint -> PolyConstraint
withRhs newRhs (LEQ v _) = LEQ v newRhs
withRhs newRhs (GEQ v _) = GEQ v newRhs
withRhs newRhs (EQ v _) = EQ v newRhs

-- | Apply shift transformation to a constraint.
-- originalVar = shiftedVar + shiftBy
-- For constraint: sum(c_i * x_i) REL rhs
-- If x_j = originalVar with coeff c_j:
--   c_j * originalVar = c_j * (shiftedVar + shiftBy) = c_j * shiftedVar + c_j * shiftBy
-- So new constraint: (replace originalVar with shiftedVar) REL (rhs - c_j * shiftBy)
applyShiftToConstraint :: Var -> Var -> SimplexNum -> PolyConstraint -> PolyConstraint
applyShiftToConstraint origVar shiftedVar shiftBy constraint =
  let (newMap, rhsAdjust) = shiftVarInMap origVar shiftedVar shiftBy constraint.lhs
  in  withRhs (subtract rhsAdjust constraint.rhs) (withLhs newMap constraint)

-- | Apply split transformation to objective function.
-- originalVar = posVar - negVar
-- coefficient c of originalVar becomes c for posVar and -c for negVar
applySplitToObjective :: Var -> Var -> Var -> ObjectiveFunction -> ObjectiveFunction
applySplitToObjective origVar posVar negVar objFunction =
  objFunction {objective = splitVarInMap origVar posVar negVar objFunction.objective}

-- | Apply split transformation to a constraint.
-- originalVar = posVar - negVar
-- coefficient c of originalVar becomes c for posVar and -c for negVar
applySplitToConstraint :: Var -> Var -> Var -> PolyConstraint -> PolyConstraint
applySplitToConstraint origVar posVar negVar constraint =
  withLhs (splitVarInMap origVar posVar negVar constraint.lhs) constraint

-- | Apply fixed-variable substitution to a constraint.
-- originalVar = value, so the term @coeff * originalVar@ is the constant
-- @coeff * value@, which moves to the right-hand side.
applyFixToConstraint :: Var -> SimplexNum -> PolyConstraint -> PolyConstraint
applyFixToConstraint fixedVar value constraint =
  case M.lookup fixedVar constraint.lhs of
    Nothing -> constraint
    Just coeff ->
      withLhs (M.delete fixedVar constraint.lhs) $
        withRhs (constraint.rhs - coeff * value) constraint

-- | Substitute a shifted variable and return the constant offset introduced.
-- The replacement variable must be fresh.
shiftVarInMap :: Var -> Var -> SimplexNum -> VarLitMapSum -> (VarLitMapSum, SimplexNum)
shiftVarInMap oldVar newVar shift coeffs =
  case M.lookup oldVar coeffs of
    Nothing -> (coeffs, 0)
    Just coeff -> (M.insert newVar coeff (M.delete oldVar coeffs), coeff * shift)

-- | Substitute oldVar = posVar - negVar in a coefficient map.
-- The replacement variables must be distinct and fresh.
splitVarInMap :: Var -> Var -> Var -> VarLitMapSum -> VarLitMapSum
splitVarInMap oldVar posVar negVar coeffs =
  case M.lookup oldVar coeffs of
    Nothing -> coeffs
    Just coeff -> M.insert posVar coeff (M.insert negVar (-coeff) (M.delete oldVar coeffs))

-- | Unapply transforms to convert a variable value map back to original variables.
unapplyTransformsToVarMap :: [VarTransform] -> VarLitMap -> VarLitMap
unapplyTransformsToVarMap transforms valMap =
  -- Apply transforms in reverse order (since we applied them with foldr)
  foldl (flip unapplyTransformToVarMap) valMap transforms

-- | Unapply a single transform to convert a variable value map back to original variables.
unapplyTransformToVarMap :: VarTransform -> VarLitMap -> VarLitMap
unapplyTransformToVarMap transform valMap =
  case transform of
    -- AddUpperBound: No variable substitution was done, nothing to unapply
    AddUpperBound {} -> valMap
    -- Shift: originalVar = shiftedVar + shiftBy
    -- So originalVar's value = shiftedVar's value + shiftBy
    Shift origVar shiftedVar shiftBy ->
      let shiftedVal = M.findWithDefault 0 shiftedVar valMap
          origVal = shiftedVal + shiftBy
      in  M.insert origVar origVal (M.delete shiftedVar valMap)
    -- Split: originalVar = posVar - negVar
    -- So originalVar's value = posVar's value - negVar's value
    Split origVar posVar negVar ->
      let posVal = M.findWithDefault 0 posVar valMap
          negVal = M.findWithDefault 0 negVar valMap
          origVal = posVal - negVal
      in  M.insert origVar origVal (M.delete posVar (M.delete negVar valMap))
    -- Fix: originalVar was substituted by a constant, so its value is known
    Fix fixedVar value -> M.insert fixedVar value valMap

-- | Pivot a feasible dictionary using Bland's anti-cycling rule in both phases.
-- Choose the least-index improving non-basic variable, then the least-index
-- basic variable among minimum-ratio ties. The fixed 'Var' ordering and exact
-- rational arithmetic ensure degenerate pivots cannot cycle. The objective row
-- is not a nonnegative basic variable and must not constrain the ratio test.
--
-- The first 'Var' is the objective variable. Its row must already be in the
-- dictionary: the objective is an ordinary row that is read, pivoted and
-- returned like any other, so the caller inserts it once before pivoting.
--
-- The 'Int' is the pivot number. Callers start it at 1 and each recursive pivot
-- increments it, so a trace can be followed pivot by pivot.
-- 'LevelInfo' gets exactly one line per pivot; the objective constant on
-- that line is the value the pivot starts from.
simplexPivot :: (MonadLogger m) => Int -> Var -> Dict -> m (Maybe Dict)
simplexPivot pivotNumber objectiveVar dictionary = do
  logMsg LevelDebug $
    "simplexPivot: pivot "
      <> showT pivotNumber
      <> " starting from system (in Dict form, objective row included):\n"
      <> Text.pack (prettyShowDict dictionary)
  case M.lookupMin (M.filter (> 0) objectiveFunc) of
    Nothing -> do
      logMsg LevelInfo $
        "simplexPivot: pivot "
          <> showT pivotNumber
          <> ": no positive objective coefficient left, optimal with objective constant "
          <> Text.pack (prettyShowRational objectiveConstant)
      pure $ Just dictionary
    Just (pivotNonBasicVar, _) ->
      case ratioTest dictionary pivotNonBasicVar of
        Nothing -> do
          logMsg LevelInfo $
            "simplexPivot: pivot "
              <> showT pivotNumber
              <> ": entering "
              <> showT pivotNonBasicVar
              <> ", ratio test failed, objective is unbounded"
          pure Nothing
        Just pivotBasicVar -> do
          logMsg LevelInfo $
            "simplexPivot: pivot "
              <> showT pivotNumber
              <> ": entering "
              <> showT pivotNonBasicVar
              <> ", leaving "
              <> showT pivotBasicVar
              <> ", objective constant "
              <> Text.pack (prettyShowRational objectiveConstant)
          let pivotedDict = pivot pivotBasicVar pivotNonBasicVar dictionary
          logMsg LevelDebug $
            "simplexPivot: pivot "
              <> showT (pivotNumber + 1)
              <> " continuing from pivoted system (in Dict form, objective row included):\n"
              <> Text.pack (prettyShowDict pivotedDict)
          simplexPivot
            (pivotNumber + 1)
            objectiveVar
            pivotedDict
  where
    objectiveRow =
      fromMaybe
        (error "simplexPivot: objective row missing from the dictionary")
        (M.lookup objectiveVar dictionary)

    objectiveFunc = objectiveRow.varMapSum

    objectiveConstant = objectiveRow.constant

    ratioTest :: Dict -> Var -> Maybe Var
    ratioTest dict enteringVar =
      case ratios of
        [] -> Nothing
        -- Pair ordering first minimizes the step, then the leaving variable.
        _ -> Just (snd (minimum ratios))
      where
        ratios =
          [ (row.constant / negate coeff, basicVar)
          | (basicVar, row) <- M.toList dict
          , basicVar /= objectiveVar
          , Just coeff <- [M.lookup enteringVar row.varMapSum]
          , coeff < 0
          , row.constant >= 0
          ]

-- Pivot a dictionary using the two given variables.
-- The first variable is the leaving basic variable.
-- The second variable is the entering non-basic variable.
-- Expects the entering variable to be present in the row containing the leaving variable.
-- Expects each row to have a unique basic variable.
-- Expects each basic variable to not appear on the RHS of any equation.
pivot :: Var -> Var -> Dict -> Dict
pivot leavingVariable enteringVariable dict =
  case M.lookup enteringVariable (dictEntertingRow.varMapSum) of
    Just enteringVariableCoeff ->
      updatedRows
      where
        -- Move entering variable to basis, update other variables in row appropriately
        pivotEnteringRow :: DictValue
        pivotEnteringRow =
          DictValue
            { varMapSum =
                M.map
                  divideByNegatedEnteringVariableCoeff
                  ( M.insert
                      leavingVariable
                      (-1)
                      (filterOutEnteringVarTerm dictEntertingRow.varMapSum)
                  )
            , constant = divideByNegatedEnteringVariableCoeff dictEntertingRow.constant
            }
          where
            divideByNegatedEnteringVariableCoeff = (/ negate enteringVariableCoeff)

        -- Substitute the pivot equation into one row. A row that does not
        -- mention the entering variable is already in the new dictionary.
        substitute :: DictValue -> DictValue
        substitute row =
          case M.lookup enteringVariable row.varMapSum of
            Just subsCoeff ->
              DictValue
                { varMapSum =
                    combineVarLitMapSums
                      (M.map (subsCoeff *) pivotEnteringRow.varMapSum)
                      (filterOutEnteringVarTerm row.varMapSum)
                , constant = subsCoeff * pivotEnteringRow.constant + row.constant
                }
            Nothing -> row

        -- Substitute the pivot equation into every other row, then swap the
        -- leaving row for the pivot row.
        updatedRows :: Dict
        updatedRows =
          M.insert
            enteringVariable
            pivotEnteringRow
            (M.map substitute (M.delete leavingVariable dict))
    Nothing -> error "pivot: non basic variable not found in basic row"
  where
    -- \| The entering row, i.e., the row in the dict which is the value of
    -- leavingVariable.
    dictEntertingRow =
      fromMaybe
        (error "pivot: Basic variable not found in Dict")
        $ M.lookup leavingVariable dict

    filterOutEnteringVarTerm = M.delete enteringVariable
