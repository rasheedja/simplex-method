# simplex-method

`simplex-method` is a Haskell library that implements the two-phase
[simplex method](https://en.wikipedia.org/wiki/Simplex_algorithm) in exact
rational arithmetic.

## Quick Overview

The `Linear.Simplex.Solver.TwoPhase` module contains phase-one feasibility
search, phase-two optimization, and a convenience `twoPhaseSimplex` entrypoint
that runs both phases.

Variables are identified by `Natural` values (natural numbers, 0 included), and
all numeric values use `Rational`:

```haskell
type Var = Natural
type SimplexNum = Rational
type VarLitMapSum = Map Var SimplexNum
```

`VarLitMapSum` represents a linear expression. For example,
`Map.fromList [(1, 2), (2, -3)]` represents `2x1 - 3x2`.

## Constraints And Objectives

Constraints use `LEQ`, `GEQ`, and `EQ`:

```haskell
data PolyConstraint
  = LEQ {lhs :: VarLitMapSum, rhs :: SimplexNum}
  | GEQ {lhs :: VarLitMapSum, rhs :: SimplexNum}
  | EQ {lhs :: VarLitMapSum, rhs :: SimplexNum}
```

Objectives use `Max` or `Min`:

```haskell
data ObjectiveFunction
  = Max {objective :: VarLitMapSum}
  | Min {objective :: VarLitMapSum}
```

## Variable Domains

`twoPhaseSimplex` accepts a `VarDomainMap` so variables can be non-negative,
unbounded, lower-bounded, upper-bounded, or bounded on both sides:

```haskell
newtype VarDomainMap = VarDomainMap {unVarDomainMap :: Map Var VarDomain}

nonNegative :: VarDomain
unbounded :: VarDomain
lowerBoundOnly :: Rational -> VarDomain
upperBoundOnly :: Rational -> VarDomain
boundedRange :: Rational -> Rational -> VarDomain
```

Variables missing from the `VarDomainMap` are treated as `unbounded`. To keep
the traditional simplex assumption that every variable is non-negative, provide
`nonNegative` for every variable in the problem.

## Solving

The main entrypoint is:

```haskell
twoPhaseSimplex ::
  (MonadLogger m) =>
  VarDomainMap ->
  [ObjectiveFunction] ->
  [PolyConstraint] ->
  m SimplexResult
```

`twoPhaseSimplex` can optimize multiple objectives over the same constraint set.
Pass an empty objective list to run phase one only.

Results are returned as:

```haskell
data SimplexResult = SimplexResult
  { feasibleSystem :: Maybe FeasibleSystem
  , objectiveResults :: [ObjectiveResult]
  }

data ObjectiveResult = ObjectiveResult
  { objectiveFunction :: ObjectiveFunction
  , outcome :: OptimisationOutcome
  }

data OptimisationOutcome
  = Optimal {varValMap :: VarLitMap}
  | Unbounded
```

For an `Optimal` result, `varValMap` contains values for original decision
variables. Variables with value zero may be absent from the map.

`twoPhaseSimplex` applies domain transformations before solving. Its
`feasibleSystem` field is therefore the feasible system for the transformed
non-negative problem, while each `Optimal.varValMap` is postprocessed back into
the original variable space.

`computeObjective` can be used to evaluate an objective against an optimal
variable map:

```haskell
computeObjective :: ObjectiveFunction -> Map Var Rational -> Rational
```

## Phase One And Phase Two

The lower-level phase functions do not apply `VarDomainMap` transformations:
every variable is taken to be non-negative. Use them when the system is
already in that form, or call `twoPhaseSimplex` when solving a problem with
variable domain metadata.

Phase one finds a feasible system:

```haskell
findFeasibleSolution ::
  (MonadLogger m) =>
  [PolyConstraint] ->
  m (Maybe FeasibleSystem)

findFeasibleSolutionReserving ::
  (MonadLogger m) =>
  Set Var ->
  [PolyConstraint] ->
  m (Maybe FeasibleSystem)
```

Phase one gives ids to its own slack, artificial and objective variables,
above every id it knows of. `findFeasibleSolution` knows the variables of the
constraints only. Use it to decide feasibility, or when every objective you
will optimize mentions only variables of the constraints. When an objective
may mention a variable that is in no constraint, use
`findFeasibleSolutionReserving` and pass the variables of the objectives, so
that phase one keeps its own ids off them:

```haskell
let reserved = collectAllVars objectives []
mFeasibleSystem <- findFeasibleSolutionReserving reserved constraints
```

Phase two optimizes one objective over a feasible system:

```haskell
optimizeFeasibleSystem ::
  (MonadLogger m) =>
  ObjectiveFunction ->
  FeasibleSystem ->
  m OptimisationOutcome
```

For an `Optimal` outcome the map holds variable values only. The slack and
artificial variables and the solver's objective variable are left out; use
`computeObjective` for the objective value.

`optimizeFeasibleSystem` calls `error` when the objective has a nonzero
coefficient on an id that the feasible system uses for a slack, artificial
or objective variable. That is the case `findFeasibleSolutionReserving`
exists to prevent. A key with coefficient 0 is accepted on any id: it does
not change the objective.

The objective must be in the variables of the feasible system. The
`feasibleSystem` of a `SimplexResult` is in the transformed variables, so an
objective in your own variables is only valid for it when no variable was
shifted, split or fixed.

## Example

```haskell
import Control.Monad.Logger (LogLevel (LevelInfo), filterLogger, runStdoutLoggingT)
import qualified Data.Map as Map
import Linear.Simplex.Solver.TwoPhase (collectAllVars, computeObjective, twoPhaseSimplex)
import Linear.Simplex.Types
  ( ObjectiveFunction (Max)
  , ObjectiveResult (ObjectiveResult)
  , OptimisationOutcome (Optimal)
  , PolyConstraint (LEQ)
  , SimplexResult (SimplexResult)
  , VarDomainMap (VarDomainMap)
  , nonNegative
  )

example :: IO ()
example = do
  let objective = Max (Map.fromList [(1, 3), (2, 5)])
      constraints =
        [ LEQ (Map.fromList [(1, 3), (2, 1)]) 15
        , LEQ (Map.fromList [(1, 1), (2, 1)]) 7
        , LEQ (Map.fromList [(2, 1)]) 4
        , LEQ (Map.fromList [(1, -1), (2, 2)]) 6
        ]
      allVars = collectAllVars [objective] constraints
      domainMap = VarDomainMap $ Map.fromSet (const nonNegative) allVars

  SimplexResult feasibleSystem objectiveResults <-
    runStdoutLoggingT $
      filterLogger (\_ logLevel -> logLevel > LevelInfo) $
      twoPhaseSimplex domainMap [objective] constraints

  case (feasibleSystem, objectiveResults) of
    (Just _, [ObjectiveResult _ (Optimal varMap)]) -> do
      print varMap
      print $ computeObjective objective varMap
    (Just _, [_]) ->
      putStrLn "Objective is unbounded"
    _ ->
      putStrLn "System is infeasible"
```

Ignoring `Rational` formatting details, this prints an optimal assignment
equivalent to:

```haskell
Map.fromList [(1, 3), (2, 4)]
29
```

## Pretty Printing

`Linear.Simplex.Prettify` provides helpers for human-readable output:

```haskell
prettyShowVarLitMapSum :: VarLitMapSum -> String
prettyShowPolyConstraint :: PolyConstraint -> String
prettyShowObjectiveFunction :: ObjectiveFunction -> String
```

## Issues

Please share any bugs you find at
[github.com/rasheedja/simplex-method/issues](https://github.com/rasheedja/simplex-method/issues).
