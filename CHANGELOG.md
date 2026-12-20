# Changelog

## 2.2.0 (20 December 2026)

SH reads HPDL and HDDL through an intermediate representation (IR) designed for both. A front end for each language builds the IR, and a lowering step builds SH's
domain and problem from it; the previous HPDL parser is removed. Before the removal, the domains and problems built
through the IR were compared with those of the previous parser for all 16 domains and 252 problems in the
repository: they were identical except for the types recorded with variables that are not declared (which
do not change the search). All 70 golden plans are unchanged. Parsing is faster: about 0.5 s instead of
0.9 s for the largest Rover problem.

### Changed behaviour

- **No bundled domains.** SH no longer ships with domains or keeps a repository of them: the folder
  `src/main/resources/repository` is removed. The domains and problems are in the repository
  [htn-domains](https://github.com/PlanX-Universe/htn-domains), and the domain and problem are always
  passed to SH. The services that depended on the bundled folder are removed:
  `PlanningServices.planWithProvidedProblemInString`, `storeProvidedDomainAndProblemInString`,
  `planWithGivenDomainAndProblemNameReturnString` and `planWithGivenDomainAndProblemNamePrintPlans`,
  the classes `Resources` and `ResourceStorer`, and the web endpoints
  `services/plan-generation/problem-in-string`, `services/plan-generation/<domain>/<problem>` and
  `services/storing/domain-and-problem`. Small domains for the unit tests are in
  `src/test/resources/repository`.
- **Type guards first.** The type conditions of action and task parameters are checked before the
  precondition instead of after it. The golden plans do not change, because these parameters are bound
  when the action or task is called.
- **Untyped parameters accept any object.** The previous parser gave an untyped parameter the condition
  `(notype ?x)`, which no object satisfies, so such actions and methods could never be applied.
- **Requirements are checked.** A declared requirement that SH does not support is an error, reported
  when the requirements are read. Unknown requirements were a parse error before; supported ones are
  now accepted under all their names (for example `:quantified-preconditions`, `:adl`). A feature used
  without its requirement gives a warning.
- **Effects are determined in the state before the action.** The conditions of conditional effects and
  the new values of numeric functions are evaluated before the action changes anything; then the
  deletions are applied, then the additions (an atom both deleted and added holds afterwards), then the
  numeric updates. Before, the conditions of conditional additions and the numeric values were evaluated
  after the deletions, so that `(when (dark ?x) (and (light ?x) (not (dark ?x))))` did not add
  `(light ?x)`. No domain in the repository depends on this: the golden plans do not change, and the
  planning times on the benchmark problems are the same within measurement noise.
- **Unnamed methods are named** after their task and position, with a warning.
- **`:requirements` and the sections of a domain or problem are optional and can come in any order**;
  so are the `:parameters`, `:precondition` and `:effect` of an action and the `:precondition` of a
  method.

### Added

- **HDDL** (total order), from files ending in `.hddl`. Methods are grouped under their tasks and their
  heads are mapped onto the task's parameters; `:subtasks` with `:ordering` are turned into a sequence,
  and orderings that are not total are rejected; method `:constraints` become part of the precondition;
  the `:htn` of a problem may have `:parameters`, which the search binds (the plan's roots are still the
  goal tasks). HDDL names keep their case. Checked on the first three problems of each of the 24 IPC 2020
  total-order domains (72 problems): 29 were solved within 60 s without loop detection, and 6 more of the
  others with `--loops left`; all 35 plans are valid according to the IPC verifier (pandaPIparser). Most
  of the others exceed the time, memory or stack, several of them because the search runs in cycles
  (with `--loops both`, some of them are solved). On the repository's HDDL versions of Blocksworld, Rover
  and Transport, SH mostly finds the same plans as on their HPDL translations.
- **Domain analysis for loop detection.** When a domain is read, SH finds the tasks that can repeat
  themselves among their descendants without an action in between (`ir.Preprocessing`); `--loops left`
  checks only those. The pruning and the plans are the same as when every task is checked (compared on
  Transport problems with up to 15,820 pruned decompositions); only the check is skipped where it cannot
  find a repetition. In the repository's domains, 0 to 7 tasks per domain are checked.
- `:constants` in domains; constants are objects of their types in every problem.
- `exists` in conditions, also under `not`. Its variables are renamed apart from the variables around it.
- `when` anywhere in an effect, not only inside `forall`; a conditional effect may add and delete atoms.
- `:goal` in problems, with `--goal on|off` (default `on`): the goal is checked after the goal tasks.
  The statistics report the setting as `goal_check` (29 fields).
- Better error reports, all with file, line and column:
  - a misspelled keyword is named, with the closest keyword (`unknown keyword ':pedicates'; did you mean
    ':predicates'?`), and other syntax errors point at the token where parsing stopped, not at the start
    of the enclosing action or task;
  - an undeclared predicate or task is reported where it is used (the previous parser named only the
    action or method);
  - a predicate, action or task used with a number of arguments it is not declared with is an error. A
    name may be declared with several numbers of arguments, as `checked` in the cafeteria domain.
- Each parse uses a new parser, so nothing is kept between parses, and parsing is safe from several
  threads (the known issue of 2.1.0 is resolved).
- A UTF-8 byte order mark at the start of a file is ignored; it was a parse error before.
- All errors, syntax errors included, are reported as `IrException` (replacing `HPDLParseException`).

### Fixed

- **Supertypes through several levels.** An object was an instance only of its own type, of the first
  supertype in the declarations and of `object`; supertypes further up, or a second one, were missed when
  a type hierarchy has more than two levels (in the IPC Depots domain, a pallet was not a surface). Now all
  supertypes are found. The golden plans do not change. (`TypingSuite`)

### Performance

Measured with Java Flight Recorder before changing anything: the largest source of allocation was the
computation of the known argument positions for every fact lookup, and in search-bound domains about 40%
of the time went to hashing and comparing atoms. Two changes:

- The known positions of a lookup and the values at them are computed in one loop, without intermediate
  pairs and lists.
- A constant computes its hash code once.

On the 8 benchmark problems (median of 3 runs, interleaved), CPU time for planning drops by 11% and
allocated memory by 30% (geometric means); Rover by 15%, allocation by 42%. The golden plans do not change.
The unification counters cost about 1% (within the noise) and stay on.

### Build

- logback 1.2.13 instead of 1.1.2; versions before 1.2 have a known deserialization vulnerability in the
  socket receiver.
- The compiler reports deprecations, unchecked type tests, features used without import, unused imports,
  private members, local values and pattern variables, and other likely mistakes (`-Xlint`); the build
  compiles without warnings. The fixes: argument lists of tuples made explicit, the implicit builders of
  conditions are classes instead of structural types (which were called through reflection), type tests
  on erased list types removed, and unused code removed (the requirement flags that the previous parser
  set, an unused method of `Task`).

### Tests

- `PreprocessingSuite` (2 tests): tasks that repeat themselves directly, after an empty task, through
  another task, and in an unordered network; tasks that repeat only after an action are not checked.
- Golden plans: 94 HDDL cases added (164 in all): the HDDL versions of the 59 IPC problems already in the
  set, and 35 problems of the IPC 2020 total-order track, all with plans checked by the IPC verifier. A
  case can set the loop detection, and `-Dsh.golden.cases` selects cases by name. A path in `cases.tsv`
  is read from the test resources, from the golden directory (`golden:`) or from a checkout of
  htn-domains (`domains:`, passed with `SH_DOMAINS`). The HDDL files of the IPC cases are kept in the
  golden directory. The golden directory is now part of the repository (`golden/`), and a CI job runs
  the test against a fixed version of htn-domains.
- `HddlSuite` (8 tests): names, ordering, method heads, head conditions, partial order rejected, `:htn`
  parameters, constraints, method errors.
- `HpdlIrSuite` (17 tests): positions, method names and variables, requirement checks and warnings,
  error reports, constants, `exists`, `when`, effects in the state before the action, untyped parameters,
  the goal check, type guard order.
- `HpdlProblemSuite` (11 tests) replaces `HPDLProblemParserSuite`: error positions, files, byte order
  mark. The other suites that used the previous parser now read through the IR.

## 2.1.0 (20 December 2026)

This release fixes errors in the state handling, the domain preprocessing and the expression
evaluation of SH, adds measurements for performance and energy studies, moves the code base to
Scala 2.13, and makes the search faster by changing how facts are stored and looked up. The fixes
to the code were first reproduced by tests that failed (named in brackets), and every change was
checked against the golden plans (see "Testing" in the README): the plans of all 70 golden cases
are identical to the plans recorded for them, except for the method name in the deployment cases
described below.

### Changed behaviour

- **Out of memory is reported as such.** When the search runs out of memory or stack, the client
  ends with the new outcome `resource limit` (exit code 5) instead of `no plan` (exit code 1), and
  the statistics file reports the status `out of memory` or `stack overflow`. Whether a plan exists
  is unknown in that case. (`ResourceLimitSuite`)
- **Type hierarchy.** An object is an instance of its declared type, of all supertypes of that type,
  and of the root type `object`. Supertypes that are named only after a dash (`truck - vehicle`) and
  the type `object` are accepted as type names. (`TypingSuite`)
- **Derived predicates bind variables.** A derived predicate (`:derived`) in a precondition now binds
  variables that are still unbound, once for each distinct way in which it holds. Typed parameters
  are accepted in `:derived` and add their types as conditions, as for action parameters. Several
  `:derived` definitions of the same predicate are alternatives. (`DomainPreprocessingSuite`)

- **Loop detection** (off by default). `--loops path` prunes a search node whose state and task network
  equal those of an ancestor on the current path; `--loops left` prunes a task that repeats itself in its
  own decomposition without an action in between, with iterative deepening on the number of allowed
  repetitions, so that no plan is lost; `--loops both` combines them. `--max-repetitions` bounds the
  deepening; when the bound is reached without a plan, the new outcome `loops pruned` (exit code 6) is
  reported. Six fields were added to the statistics file. Each task carries a flag that says whether it may
  repeat itself; until a domain analysis sets it, every task is checked. (`LoopDetectionSuite`,
  `CliOptionsSuite`)

### Fixed

- **Removing an atom** that is not in the state could delete another atom of the same predicate.
  Adding an atom that is already in the state created a duplicate. The state is now a set.
  (`StateUndoSuite`)
- **Undo of an operator** was recomputed from the state after the operator, which removed atoms that
  were already true, added atoms that were false, did not restore atoms deleted by `forall` effects,
  and did not restore numeric fluents. `execute` now records the changes it makes and `undo` reverts
  exactly these. (`StateUndoSuite`)
- **Numeric fluents** that shared a value could no longer be found by their value after an update.
  (`StateUndoSuite`)
- **Unordered task lists** with equal tasks, such as `(unordered (t a) (t a))`, produced no ordering
  at all. (`DomainPreprocessingSuite`)
- **Derived predicates in method preconditions** made the domain fail to load: the unapplied axiom was
  inserted into the precondition, and the check for undefined predicates did not accept axioms.
  (`DomainPreprocessingSuite`)
- **`forall` conditions** did not see the variables bound outside them. (`DomainPreprocessingSuite`)
- **`or` conditions** evaluated their left operand twice. (`DomainPreprocessingSuite`)
- **A debug print** (`here`) in unification was removed. (`DomainPreprocessingSuite`)
- **`Statistics.status`** is reset at the start of each planning run.
- **Example domains in the repository:** `dwr` declared `(ar ?r ?l)` instead of `(at ?r ?l)` and used
  the undeclared type `object` (now built in); `rover` used the undeclared predicate `visited`;
  in `forall`, the method `all-packages-already-loaded` required every package to be at the city
  and in the truck, which no state satisfies, and now requires every package at the city to be in
  the truck (`imply`). All three now solve and are part of the golden plans.
- **Unnamed method in the deployment domain.** HPDL allows methods without a name, but the IPC plan
  output then writes an empty method name, which the IPC format does not allow. The third method of
  `makeRun` is now named `require-port-inactive`, like the corresponding method of `activate`. In the
  golden plans of the four deployment cases, only this method name changed.

### Added

- **Measurements** (`utility/Measurement.scala`). Parsing and planning are timed with a monotonic
  nanosecond clock. Seven fields were added to the statistics file: `parsing_cpu_ms`,
  `planning_cpu_ms`, `allocated_mb`, `heap_peak_mb`, `gc_count`, `gc_time_ms`, `process_cpu_ms`.
  The 13 existing fields keep their names and meaning. (`MeasurementSuite`, `StatisticsJsonSuite`)
- **Unification counters:** `unification_calls` and `unification_successes` in the statistics file.
- **Lookup profile per predicate**, enabled with `-Dsh.profile=true`: number of lookups, candidate
  facts scanned and matching facts per predicate, written as `lookups_by_predicate`.
- **Golden plan test** (`GoldenPlanSuite`). It plans every case listed in a golden directory and
  compares the IPC output byte for byte. The golden directory is kept outside the repository and
  passed with `SH_GOLDEN` or `-Dsh.golden`; without it the test is skipped.

### Performance

The search order and the plans found are unchanged.

- **Scala 2.13** (see Build).
- **Unification** walks both argument lists in one loop, without intermediate collections, and
  substitution returns the argument list itself when it has no variables or the binding is empty.
  (`UnifySuite`)
- **Fact index.** Membership is answered by a hash map from fact to insertion number. A lookup with
  all arguments bound is a membership test and needs no unification. For lookups that bind some
  positions, an index on exactly those positions is built on first use and kept up to date from then
  on, so changes to the state only update the indexes that the search uses. All indexes order facts
  newest first, as before, and a lookup iterates a snapshot of the state, as before.
  (`FactIndexSuite`, including a randomised comparison with the previous behaviour)
- **Conditions that only filter** (a negation, a comparison, a `forall`, or an atom whose variables
  are all bound) are checked right after the condition that binds their last variable.
  Disjunctions and implications are not moved. (`ConditionOrderSuite`, including a randomised
  comparison of the bindings and their order) This step had no measurable effect on the benchmark
  problems below.

Median planning time and allocation over three runs (fresh JVM, 1.5 GB heap, JDK 11):

| Problem | Time 2.0.0 | Time 2.1.0 | Allocated 2.0.0 | Allocated 2.1.0 |
|---|---|---|---|---|
| IPC Blocksworld p06 | 18.3 s | 7.1 s | 25.2 GB | 12.0 GB |
| IPC Blocksworld p08 | 16.0 s | 7.4 s | 22.9 GB | 11.5 GB |
| IPC Blocksworld-ext p04 | 2.4 s | 1.3 s | 3.0 GB | 1.5 GB |
| IPC Rover p16 | 1.04 s | 0.23 s | 1.0 GB | 0.19 GB |
| IPC Rover p20 | 6.1 s | 0.50 s | 4.8 GB | 0.73 GB |
| IPC Rover p21 | 6.3 s | 0.52 s | 4.7 GB | 0.68 GB |
| Deployment, p-withduplication | 6.9 s | 0.85 s | 11.5 GB | 1.1 GB |
| Deployment, p-withoutDuplication | 5.7 s | 0.76 s | 9.1 GB | 0.9 GB |

Unifications fell by 85 to 98 % on these problems.

On all 252 problems of the repository (the 12 examples and 240 IPC problems; 60 s and 1.5 GB per
problem), 2.0.0 solves 67 and 2.1.0 solves 100 without loop detection and 160 with `--loops left`.
No problem solved by 2.0.0 is lost, and on the 100 problems solved both with and without loop
detection the plans are identical. On these problems, `--loops left` takes a median 1.25 times the
planning time, because it checks every task.

### Build

- Scala 2.11.12 to 2.13.16. Library users of SH need Scala 2.13.
- `scala-parser-combinators` 1.0.2 to 1.1.2 (the version that Akka 2.5 requires).
- Removed unused dependencies: `spray-client`, `spray-routing`, the `scalatest` snapshot, the
  duplicate `akka-http` entry, the explicit `akka-http-core`, and the unused `commonsCodecV`.
- Added `junit-interface`, so that `sbt test` runs the JUnit suites.
- Test suites run one after another (`Test / parallelExecution := false`), because the HPDL parser
  objects keep state between parses.
- Deprecation warnings under Scala 2.13 were removed, in the code and in the tests.

### Tests

- New suites: `StateUndoSuite`, `DomainPreprocessingSuite`, `ResourceLimitSuite`, `TypingSuite`,
  `MeasurementSuite`, `UnifySuite`, `FactIndexSuite`, `ConditionOrderSuite`, `LoopDetectionSuite`,
  `GoldenPlanSuite`.
- `PlanIpcSuite` and `TransportPlanDecompositionSuite` read their domain and problem from
  `src/main/resources/repository` instead of the former `data/` folder.
- `StatisticsJsonSuite` checks the 28 fields of the statistics file.

### Known issues

- **Unbounded recursion in the IPC Transport domain.** The method `m_drive_to_via` decomposes
  `get_to` into another `get_to` without any condition that prevents cycles, so depth-first search
  does not end. The original HDDL domain has the same method. With `--loops left`, 76 of the 80 IPC
  Transport problems are solved within 60 s (16 without loop detection).
- **Unordered method bodies** (`:tasks (unordered ...)`) are not supported by the search; only goal task
  lists may be unordered.
- **IPC Satellite** problems time out: with complete backtracking, methods that accept any satellite,
  instrument and calibration direction (as in the original HDDL domain) lead to a very large search.
- **The HPDL parser objects keep state between parses**, so parsing is not safe from several threads,
  for example under concurrent REST requests.
