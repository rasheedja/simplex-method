# Changelog for simplex-method

## Unreleased changes

- Breaking change: variable ids are natural numbers, 0 included: `type Var = Int` becomes `type Var = Natural` (`Numeric.Natural`, from `base`). Every type that mentions `Var` changes with it: `VarLitMap`, `VarLitMapSum`, `VarDomainMap`, `Dict`, `Tableau`, `FeasibleSystem`, `VarTransform`, and the `Set Var` of `collectAllVars` and `findFeasibleSolutionReserving`. Literal ids compile unchanged; ids computed as `Int` need `fromIntegral`. A negative id throws an arithmetic underflow at run time, whether it comes from `fromIntegral`, a subtraction or a literal (GHC warns about the literal, `-Woverflowed-literals`), and `read` no longer parses one. `Show` and `Read` of non-negative ids are unchanged, and so are the solver's answers. ([#47](https://github.com/rasheedja/simplex-method/pull/47))
- Keep slack, artificial and objective variable ids off every variable of the given constraints: phase one chose its slack, artificial and objective variable ids above the variables of the constraints that survive simplification, so a variable that only occurs in a dropped constant constraint (such as `0 * x7 <= 1`) could share its id with the objective variable, and `twoPhaseSimplex` then reported the objective value as that variable's value, possibly outside its domain. The wrong value could also surface through the fresh variable of a shifted variable (a variable with a non-zero lower bound that only occurs in such a constraint came back as the objective value plus its bound) and through `findFeasibleSolution` followed by `optimizeFeasibleSystem`. The ids are now chosen above every variable of the system as given. Slack, artificial and objective variable ids only move for systems that contain such a variable. ([#46](https://github.com/rasheedja/simplex-method/pull/46))

- Stop rebuilding the dictionary on every pivot: `pivot` no longer goes through `M.fromList $ map (uncurry updateRow) $ M.toList dict`, which reconstructed every row to change one and rename another. It deletes the leaving row, rewrites the remaining rows' values in place with `M.map` — keeping the tree shape, with a row that does not mention the entering variable returned unchanged — and inserts the solved pivot row once under the entering variable, so a basis change costs one delete plus one insert; `pivotEnteringRow`, the error paths and every message are unchanged. `pivot` is exported for tests, which add a direct three-row pivot test asserting the basis key set, every hand-computed row (including the objective row) and the invariant that the pivoted dictionary's values at non-basics zero satisfy every equation of the original dictionary. No behaviour change. ([#45](https://github.com/rasheedja/simplex-method/pull/45))
- Drop the `lens` and `generic-lens` dependencies: `removeArtificialBasics` updates `varMapSum` with plain record syntax, `applyShiftToConstraint` and `applySplitToConstraint` go through new `withLhs`/`withRhs` helpers that match the `LEQ`/`GEQ`/`EQ` constructors instead of a field update the shared `lhs`/`rhs` names make ambiguous, and `pivot` builds its two `DictValue` rows directly, so both stanzas lose the two packages, the `OverloadedLabels` extension and the three `import Data.Generics.Labels ()` imports while `OverloadedRecordDot` stays. No behaviour change. ([#39](https://github.com/rasheedja/simplex-method/pull/39))
- Substitute a variable whose lower and upper bounds coincide as a constant: `boundedRange v v`, the domain shape `LPPaver2` passes for fixed parameters, now produces a single `Fix var value` transform instead of a `Shift` plus an `AddUpperBound` row, so a fixed variable no longer costs a fresh variable or a `fresh <= 0` row. `Fix` deletes the variable from the objective (its term is a constant, and the objective value is still computed on the value map that unapplying restores), moves `coeff * value` onto the right-hand side of every constraint it appears in, leaves a constraint that becomes constant to the existing tautology/contradiction handling, and puts `var = value` back when the solution is unapplied; the fixed ids are also reserved so a slack variable cannot reuse one. Fold order and fresh-id allocation for every other transform are unchanged. ([#40](https://github.com/rasheedja/simplex-method/pull/40))
- Replace the quadratic `simplifySystem` with a single grouping pass: constraints are bucketed by their `(lhs, rhs)` key in a `Data.Map` and each key's reduction is emitted at the position of the constraint it is derived from, so the per-constraint `filter` and `(\\)` rescan and the trailing `nub` are gone and the cost drops from O(n²) to O(n log n). The result is identical to the old `nub . reduceSystem` on every input and in the same order, including the corner where a repeated `LEQ` (or `GEQ`) survives next to an absorbed constraint of another relation, so slack and artificial ids are still allocated in the same order and the Bland tie-breaks and pinned pivot answers do not move; the spec keeps the old implementation as `simplifySystemReference` and asserts equality, order included, on 500 random small systems. ([#43](https://github.com/rasheedja/simplex-method/pull/43))
- De-duplicate the two-phase spec with a shared `SpecSupport` helper module: `solveNonNeg`/`solveWith` run a solve under `runNoLoggingT`, and `expectOptimal`/`expectOptimalValues`/`expectUnbounded`/`expectInfeasible`/`expectOutcomes` assert the result shape and report the actual result on failure, so 129 solve sites and 131 assertions no longer repeat the all-variables-non-negative domain map, the `runStdoutLoggingT` filter and the hand-written fall-throughs, and no test writes solver warnings to stdout. All 268 test cases, their descriptions and every expected variable map and objective value are unchanged; the spec shrinks from 3747 to 2785 lines and still builds warning-free under `-Wall`. ([#37](https://github.com/rasheedja/simplex-method/pull/37))
- Turn on warnings: the library and test suite now build with `-Wall -Wcompat -Wincomplete-record-updates -Wincomplete-uni-patterns -Wredundant-constraints`, and GHC reports no warnings on the Stack GHC (warnings stay non-fatal, so a newer compiler that adds a check cannot break CI). Fixing them removes the unused `Data.List`, `Data.Ratio`, `GHC.Real` and `fromJust`/`mapMaybe`/`nonNegative` imports, renames the phase-one `where` bindings that were shadowed by their own parameters, and replaces the non-exhaustive pattern bindings in the tests with total bindings. `dictionaryFormToTableau`, which no library code called, moves out of `Linear.Simplex.Util` into the test suite. No behaviour change. ([#36](https://github.com/rasheedja/simplex-method/pull/36))
- Transform the constraints once per solve instead of once per objective: `preprocess` takes the already-collected variable set, `applyTransform` is split into `applyTransformToObjective` and `applyTransformToConstraints`, and the zero-objective case no longer fabricates a `Max M.empty` objective to reuse the combined fold, so solving `n` objectives over one constraint set no longer rebuilds the transformed constraints `n + 1` times. `getTransform` matches on the lower bound once instead of twice and drops the dead `lowerTransforms`/`varOffset` bindings. No behaviour change: the transforms are still folded in the same order, so the constraint list and fresh-variable ids are unchanged. ([#35](https://github.com/rasheedja/simplex-method/pull/35))
- Build the phase-two objective row in one place: the `null artificialVars` branch in `optimizeFeasibleSystem` and the `normalObjective`/`adjustedObjective` split are gone, the objective is sign-normalised once for the direction of optimisation and every variable that is basic after phase one is back-substituted into it, so the plain row is the degenerate case rather than a separate construction; `displayResults` regains the objective sign with the same single `isMax` check and drops slack and artificial rows with one `M.withoutKeys`. No behaviour change. ([#34](https://github.com/rasheedja/simplex-method/pull/34))
- Simplify phase-one variable construction: `systemInStandardForm` and `systemWithArtificialVars` now thread the next fresh id through `mapAccumL` instead of hand-written recursion, the artificial-variable ladder is replaced by the single rule it implemented (no basic var, or `r /= 0` with a basic coefficient of the opposite sign), and the `error "1"` branch and the non-EQ catch-all report what went wrong. Slack and artificial ids are still allocated in constraint order, so pivot choices and answers are unchanged. ([#33](https://github.com/rasheedja/simplex-method/pull/33))
- Keep the objective as an ordinary row of the `Dict` while pivoting: `simplexPivot` takes the objective `Var` instead of a separate `PivotObjective` record and returns the `Dict` with that row still in it, so a pivot no longer inserts the row, looks it back up, deletes it and rebuilds the record. Removes the `PivotObjective` type, `insertPivotObjectiveToDict` and `prettyShowPivotObjective`. ([#32](https://github.com/rasheedja/simplex-method/pull/32))
- Remove the clock from logging: `logMsg` no longer timestamps messages, so `MonadIO` is not required by `findFeasibleSolution`, `optimizeFeasibleSystem`, `twoPhaseSimplex` or `simplexPivot` any more (only a breaking change for callers that pattern-matched the constraint), and `twoPhaseSimplex` now runs in a pure monad under `runNoLoggingT`; the new `runTimestampedStdoutLoggingT` restores the old timestamped output at the log sink. Traces follow a pivot counter instead of wall-clock time, with one `LevelInfo` line per pivot and pretty-printed dictionaries moved to `LevelDebug`. ([#31](https://github.com/rasheedja/simplex-method/pull/31))
- Shift every nonzero lower bound onto a fresh variable through `Shift` instead of adding a `GEQ` row, so a bounded variable's upper bound stays a `LEQ` row whose slack is feasible at the origin: positive lower bounds no longer create artificial variables or run the phase-one pivot loop at all. Removes the `AddLowerBound` constructor from `VarTransform`. ([#30](https://github.com/rasheedja/simplex-method/pull/30))
- Add solver-level property tests on small bounded linear programs: every optimal answer is checked to be feasible inside its domains, its objective value is checked against a brute-force vertex enumeration, and each objective's result is checked not to depend on the other objectives requested alongside it. ([#29](https://github.com/rasheedja/simplex-method/pull/29))
- Reserve every variable that appears in an objective when allocating slack and artificial variable ids in phase one, so a variable that appears only in an objective no longer shares an id with a slack variable and silently returns a wrong optimum. ([#27](https://github.com/rasheedja/simplex-method/pull/27))
- Remove an unreachable objective-row lookup branch in `findFeasibleSolution` and correct its inverted phase-one objective RHS error message. ([#26](https://github.com/rasheedja/simplex-method/pull/26))
- Decide constant constraints, whose left-hand side has only zero coefficients, before phase one: a contradiction returns infeasible instead of crashing on an empty variable list, and tautologies are dropped. ([#28](https://github.com/rasheedja/simplex-method/pull/28))
- Prevent degenerate simplex pivot cycles by using Bland's least-index entering and leaving rules in both phases. Tied optimal solutions may select different variable values while preserving the objective optimum.
- Remove zero-valued artificial basic variables before phase two, preserving the original constraints when a degenerate phase-one optimum leaves artificials in the basis.
- Support zero objectives after the artificial-variable phase and replace custom coefficient-map merging with standard Data.Map operations. ([#18](https://github.com/rasheedja/simplex-method/pull/18))
- Correct fractional coefficients in pretty-printed expressions and remove trailing plus separators. ([#19](https://github.com/rasheedja/simplex-method/pull/19))
- Share shift and split coefficient-map transformations between objectives and constraints, and simplify access to their fields. ([#23](https://github.com/rasheedja/simplex-method/pull/23))
  - Avoid ambiguous constraint record updates using the existing field lenses, group the substitution helpers together, and test them directly.
- Use standard Data.Map selection and deletion operations for solver variable filtering. ([#20](https://github.com/rasheedja/simplex-method/pull/20))
- Remove unused pivot bindings and give the active row-update helper a descriptive name. ([#21](https://github.com/rasheedja/simplex-method/pull/21))
- Extract optimal variable values directly from dictionary constants without an intermediate tableau conversion. ([#22](https://github.com/rasheedja/simplex-method/pull/22))
- Remove QuickCheck from the library dependencies while retaining it for property tests. ([#24](https://github.com/rasheedja/simplex-method/pull/24))
- `twoPhaseSimplex` now takes a `VarDomainMap` as its first argument
  - Specify each variable's domain using smart constructors: `nonNegative`, `unbounded`, `lowerBoundOnly`, `upperBoundOnly`, or `boundedRange`
  - Variables not in the `VarDomainMap` are assumed to be `unbounded`
  - To keep the same behaviour as before (all vars non-negative), use `nonNegative` for all variables
- `twoPhaseSimplex` now takes a list of `ObjectiveFunction`s instead of a single one
  - Optimise multiple variables against one constraint set in a single call
  - Pass an empty list to run Phase 1 only (feasibility check)
- `twoPhaseSimplex` now returns `SimplexResult` instead of `Maybe Result`
  - `SimplexResult` contains `Maybe FeasibleSystem` and `[ObjectiveResult]`
  - Each `ObjectiveResult` pairs an `ObjectiveFunction` with its `OptimisationOutcome`
  - `OptimisationOutcome` is either `Optimal { varValMap }` or `Unbounded`
- `optimizeFeasibleSystem` now returns `OptimisationOutcome` instead of `Maybe Result`
- Restructured `VarDomain` type to support upper bounds
  - Replaced `NonNegative`, `LowerBound SimplexNum`, and `Unbounded` constructors with a single `Bounded { lowerBound :: Maybe SimplexNum, upperBound :: Maybe SimplexNum }` record
  - Added smart constructors: `unbounded`, `nonNegative`, `lowerBoundOnly`, `upperBoundOnly`, and `boundedRange`
- Added `VarDomainMap` newtype for mapping variables to their domains
- Added `VarTransform` type with `AddLowerBound`, `AddUpperBound`, `Shift`, and `Split` constructors
- Removed `Result`, `SimplexMeta`, `SystemWithSlackVarRow`, `Equation` types
- Removed `extractObjectiveValue` and `foldDictValue` utility functions
- Renamed `prettyShowVarConstMap` to `prettyShowVarLitMapSum`
- Widened dependency version bounds (supports GHC 9.2–9.12)
- Removed `package.yaml`; `simplex-method.cabal` is now maintained directly
- Use HSpec for tests
- Add Nix flake
- Add Makefile with cabal and stack support
- Add CI for cabal (GHC 9.2–9.12), stack (LTS 22.44), and Nix
- Explicit import lists on all modules
- Bump Stackage LTS to 22.44

## [v0.2.0.0](https://github.com/rasheedja/simplex-method/tree/v0.2.0.0)

- Setup CI
- Use fourmolu formatter
- Add better types
- Use lens
- Use RecordDot syntax
- Add logging
- Improve Docs
- More Tests
- Bump Stackage LTS
- Rename Linear.Simplex.Simplex -> Linear.Simplex.TwoPhase.Simplex

## [v0.1.0.0](https://github.com/rasheedja/simplex-method/tree/v0.1.0.0)

- Initial release
