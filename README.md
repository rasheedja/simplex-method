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
  , transforms :: [VarTransform]
  , originalVars :: Set Var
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

The last two fields connect the transformed problem to yours. `transforms` is
the list of transformations that were applied, and `originalVars` is the set of
variables of the problem as given (`collectAllVars` of the objectives and the
constraints). Both are filled in for an infeasible problem too. They are what
is needed to optimize a further objective over the feasible system: see
"Optimizing A Further Objective".

`computeObjective` can be used to evaluate an objective against an optimal
variable map:

```haskell
computeObjective :: ObjectiveFunction -> Map Var Rational -> Rational
```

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

  SimplexResult feasibleSystem objectiveResults _ _ <-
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
objective in your own variables has to be transformed first: see the next
section.

## Optimizing A Further Objective

After `twoPhaseSimplex` has returned, another objective can be optimized over
the same constraints without solving again. The feasible system of the result
is in the transformed variables, so the objective is transformed first and the
outcome is mapped back:

```haskell
optimizeFurther ::
  (MonadLogger m) =>
  SimplexResult ->
  ObjectiveFunction ->
  m (Maybe OptimisationOutcome)
optimizeFurther (SimplexResult mFeasibleSystem _ transforms originalVars) furtherObjective
  | not (Map.keysSet (objective furtherObjective) `Set.isSubsetOf` originalVars) =
      error "optimizeFurther: the objective mentions a variable the problem never had"
  | otherwise =
      for mFeasibleSystem $ \feasibleSystem -> do
        let transformedObjective = foldr applyTransformToObjective furtherObjective transforms
        outcome <- optimizeFeasibleSystem transformedObjective feasibleSystem
        pure (postprocess originalVars transforms outcome)
```

(`for` is from `Data.Traversable`, and `Map` and `Set` are `Data.Map` and
`Data.Set`; `objective` is exported by `Linear.Simplex.Types` and the other
functions by `Linear.Simplex.Solver.TwoPhase`.) After the check on the
objective's variables, which is explained below, the steps are:

1. Apply every transform to the objective with `applyTransformToObjective`, by
   a `foldr` over the list. This is the order in which `twoPhaseSimplex`
   applies them.
2. Call `optimizeFeasibleSystem` with the transformed objective.
3. Call `postprocess` with the two stored values. For an `Optimal` outcome it
   undoes the transforms on the variable map, in the order of the list, and
   then keeps the original variables only. In the map it is given, a variable
   that is missing has the value 0.

The result is `Nothing` when the problem is infeasible. Otherwise it is the
outcome that `twoPhaseSimplex` gives for the objective when it is passed in the
same call as the others.

That holds for a further objective that mentions only variables of the problem
as given, and the first guard of the function is there to make sure of it. It
calls `error` for an objective with a key outside `originalVars`; a key with
coefficient 0 counts. Keep the check when you write the steps yourself. A
variable that the problem never had has no transform, and without the check
one of three things happens. When its id is used for nothing else, it is
treated as a non-negative variable that is in no constraint, whatever the
`VarDomainMap` says of it, and it is left out of the result. But the solver
numbers its own variables from just above the largest id of the problem, so
the id of a new variable is likely to be one of them. When it is the id of a
slack, artificial or objective variable, `optimizeFeasibleSystem` calls
`error`, unless the coefficient is 0. When it is the id of the fresh variable
of a shifted or split variable, the answer can be wrong, and nothing reports
it: for `x1 >= 2` and `x1 <= 5`, the three steps give the further objective
`Max x1 + x2` an optimum at `x1 = 5`, where it is unbounded for a non-negative
`x2`.

A variable is part of the problem when any objective or constraint of the first
call mentions it, even with coefficient 0. A domain in the `VarDomainMap` alone
does not make it part of the problem. So a variable that a later objective
will need can be declared in the first call: mention it there, with coefficient
0 in an objective if nothing else mentions it, and give it its domain in the
`VarDomainMap`. For `x1 >= 2` and `x1 <= 5` again, a first call with the
objective `Max x1 + 0·x2` and the domain `0 <= x2 <= 4` makes `x2` an original
variable, and the function then gives `Max x1 + x2` its optimum, `x1 = 5` and
`x2 = 4`, as `twoPhaseSimplex` does for both objectives in one call. For a
variable that the first call did not declare, call `twoPhaseSimplex` again with
every objective.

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
