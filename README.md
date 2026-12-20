# SH Planning System

SH is a software system designed to solve complex planning problems in various domains. It is based on state-based Hierarchical Task Network (HTN) planning and relies on a version of the Hierarchical Planning Definition Language (HDPL) for specifying planning problems. What sets SH apart is its modular and service-oriented architecture, providing flexibility, extensibility, and maintainability. The SH planning system offers versatile capabilities, including modular parsing of planning problems, quick variable binding and predicate grounding on the fly during plan generation, resource-efficient plan generation, and seamless integration into other larger systems. These capabilities make SH suitable for addressing real-world challenges in planning, automation, assistance, and decision-making.

## Getting Started

### Prerequisites

- JDK 8 or later (tested with JDK 11)
- Scala 2.13.16
- sbt 
- Dependencies specified in `build.sbt`

### Installation
Clone the repository and build the project using `sbt` to prepare the codebase for use.

### Building

Build a standalone jar with `sbt assembly`; it is written to `target/scala-2.13/sh-mb.jar`.

### Domains and problems

SH does not ship with domains. The HTN domains and problems that were used with SH, and further
ones, are in the repository [htn-domains](https://github.com/PlanX-Universe/htn-domains), organised
as `<group>/<domain>/<hpdl|hddl>/domain.<ext>` with the problems in `problems/`. Clone it next to SH
and give the files to SH on the command line. The IPC domains in HDDL are not part of it; see the
IPC repositories, for example https://github.com/panda-planner-dev/ipc2020-domains.

A few small domains for the unit tests are in `src/test/resources/repository`.

### Usage

SH is run from the command line with a domain and a problem in HPDL or HDDL (total order):

```
java -Xss64m -jar target/scala-2.13/sh-mb.jar <domain.hpdl|.hddl> <problem.hpdl|.hddl> [--format simple|ipc] [--plan <file.txt>] [--stats <file.json>]
     [--loops off|path|left|both] [--max-repetitions <n>] [--goal on|off] [--energy]
```

- `--format ipc` (default) prints the plan in the IPC plan format, with the task decomposition;
  `--format simple` prints the actions and a summary of the statistics.
- `--plan <file.txt>` writes the plan to a file instead of printing it.
- `--stats <file.json>` writes the statistics of the run to a JSON file (see below).
- `--loops` sets the loop detection (default `off`; see below).
- `--max-repetitions <n>` limits the repetitions allowed by `--loops left` (default: no limit).
- `--goal` sets whether the state goal of the problem (`:goal`) is checked (default `on`; see below).
- `--energy` is reserved; energy is not measured by SH itself.

The search is recursive, so a larger thread stack (`-Xss64m`) is recommended for larger problems.
The heap size is set as usual, for example `-Xmx2g`.

The exit code tells the outcome of the run:

| Code | Outcome | Meaning |
|---|---|---|
| 0 | solved | A plan was found. |
| 1 | no plan | The search ended without a plan. |
| 2 | error | Wrong command-line arguments. |
| 3 | domain mismatch | The problem refers to another domain. |
| 4 | error | The domain or problem could not be read or processed. |
| 5 | resource limit | The search ran out of memory or stack; whether a plan exists is unknown. |
| 6 | loops pruned | No plan was found with up to `--max-repetitions` repetitions; a plan that needs more may exist. |

### Loop detection

Depth-first search does not end when a task can decompose into itself without making progress. In the
IPC Transport domain, for example, `get_to` can decompose into another `get_to` and back. Loop detection
prunes such repetitions. It is off by default, so that results stay comparable with earlier versions.

- `path` prunes a search node whose state and task network are equal to those of an ancestor on the
  current search path. No plan is lost, but when several plans are requested, plans that contain such a
  cycle are left out.
- `left` prunes the decomposition of a task when one of its ancestors in the decomposition is the same
  ground task and no action has been executed in between; the state is then the same. The search first
  allows no repetition; if it pruned and found no plan, it is repeated allowing one more repetition, and
  so on (iterative deepening), so no plan is lost. `--max-repetitions` bounds the number of passes;
  when the bound is reached, the outcome is `loops pruned`.
- `both` applies both checks.

`left` checks only the tasks that can repeat themselves without an action in between. A domain analysis
finds them when the domain is read: a task can be followed by the first subtask of each of its methods,
and by the next subtask when the ones before it can be done without any action; the tasks on a cycle of
this relation are checked. In the IPC Transport domain this is `get_to`; in Rover, no task. For
performance comparisons across domains, use the same setting for all domains.

### Language

SH reads HPDL. Besides actions, tasks with methods, and derived predicates, a domain can declare
`:constants`, and a problem can state a goal with `:goal` after its `:goal-tasks`. Conditions can use
`and`, `or`, `not`, `imply`, `forall`, `exists`, equality and numeric comparisons; effects can use
`forall` and `when`, also outside `forall`. Untyped parameters accept any object. All effects of an
action, including the conditions of conditional effects, are determined in the state before the action;
then the deletions are applied, then the additions.

The requirements in `:requirements` are checked when they are read: SH stops with an error naming any
requirement it does not support. A domain that uses a feature without declaring its requirement (for
example a negated condition without `:negative-preconditions`) gets a warning naming the requirement.
A method without a name is named after its task and position (`makeRun-3`), with a warning.

SH also reads HDDL, the language of the IPC hierarchical planning track, for totally ordered domains;
files ending in `.hddl` are read as HDDL. Subtasks given with `:subtasks` and `:ordering` must be totally
ordered; SH rejects other orderings. A problem's `:htn` may have `:parameters`; the search binds them.
Unlike HPDL, HDDL names keep their case, so that plans in the IPC format can be checked with the IPC
verifier (`pandaPIparser -v domain.hddl problem.hddl plan.txt`).

**State goals.** With a `:goal`, a plan must also reach the goal: SH appends a check of the goal after
the goal tasks, and backtracks when the goal does not hold. `--goal off` leaves the check out and
solves a weaker problem; SH then warns that the goal is not checked. For performance comparisons
across domains, use the same setting for all domains.

### Example

```
java -Xss64m -jar target/scala-2.13/sh-mb.jar --format simple \
  ../htn-domains/realistic/deployment/hpdl/domain.hpdl \
  ../htn-domains/realistic/deployment/hpdl/problems/p-dashboard.hpdl
```

Output (log lines omitted; times depend on the machine):

```
Plan 1:
   1) createinstance(dashboard)
   2) createinstance(apache2)
   3) start(1.0)
   4) bind(httpd,0.0,1.0)
   5) start(0.0)
   6) createinstance(cassandra)
   7) start(2.0)
   8) run(2.0)
   9) bind(cass-up,0.0,2.0)
  10) run(0.0)

-------------------------------------------* Statistics *-------------------------------------------
Number of found plans: 1
First plan length: 10
*************************************************
Parsing time: 459.081767 ms (CPU 440.198198 ms)
Plan-generation time: 25.10545 ms (CPU 24.924559 ms)
Memory usage: 13.099064 MB
Allocated during planning: 1.545568 MB, peak heap: 13.099064 MB
Garbage collections during planning: 0 (0 ms)
Unifications: 142 (successful: 142)
*************************************************
Number of evaluated states: 34
Number of decomposed tasks: 24
Number of recursions: 36
----------------------------------------------------------------------------------------------------
```

### Statistics

With `--stats <file.json>`, SH writes one JSON object per run:

| Field | Meaning |
|---|---|
| `domain`, `problem`, `planner` | File names of the domain and problem; `SH-MB` |
| `status` | `solved`, `no plan`, `loops pruned`, `out of memory`, `stack overflow`, `domain mismatch` or `error` |
| `plan_length` | Number of actions in the first plan |
| `parsing_time_ms`, `planning_time_ms` | Wall-clock time of parsing and of planning (monotonic clock) |
| `parsing_cpu_ms`, `planning_cpu_ms` | CPU time of the thread that parses or plans |
| `process_cpu_ms` | CPU time of the whole JVM up to the end of the run, including start-up, JIT compilation and garbage collection |
| `allocated_mb` | Memory allocated by the planning thread during planning |
| `heap_peak_mb` | Peak heap use during planning; includes garbage not yet collected, so it depends on heap size and collector |
| `heap_used_mb` | Heap in use at the end of planning |
| `gc_count`, `gc_time_ms` | Garbage collections during planning and their duration |
| `evaluated_states`, `decomposed_tasks`, `recursive_calls` | Search counters |
| `unification_calls`, `unification_successes` | Unifications of a condition with a fact, and how many succeeded |
| `loop_detection`, `max_repetitions` | The loop detection setting and its limit (-1: no limit) |
| `loop_pruned_path`, `loop_pruned_left` | Nodes pruned by each check |
| `deepening_passes`, `final_repetitions` | Search passes, and the number of repetitions allowed in the last one |
| `goal_check` | `on`: the problem has a state goal and it is checked; `off`: it has one that is not checked; `none`: it has none |
| `energy_parsing_j`, `energy_planning_j` | Empty; reserved for external energy measurements |

Allocation counting needs a HotSpot JVM; elsewhere `allocated_mb` is -1.
With `-Dsh.profile=true`, the file also contains `lookups_by_predicate`: for each predicate, the
number of fact lookups, the candidate facts scanned and the facts that matched. Profiling costs a
little time per lookup and is off by default.

## Testing

`sbt test` runs the JUnit test suites. The suites run one after another, because the run statistics
are kept in one global object.

The golden plan test re-plans a fixed set of problems and compares the plans, byte for byte, with
plans recorded earlier. It detects any change to the plans SH finds. The golden directory holds a
`cases.tsv` (case name, domain and problem, and optional options) and a `plans/` folder with the
expected IPC output; the folder is `golden` in the repository, and its README describes the cases. A
domain or problem path in `cases.tsv` is read from `src/test/resources/repository` when it has no
prefix, from the golden folder when it starts with `golden:`, and from a checkout of htn-domains when it
starts with `domains:`. The test is skipped unless `SH_GOLDEN` is set; CI runs it against a fixed version
of htn-domains:

```
SH_GOLDEN=golden SH_DOMAINS=../htn-domains sbt "testOnly org.planx.sh.GoldenPlanSuite"
```

The cases cover HPDL and HDDL (including HDDL versions of the IPC problems and problems of the IPC
2020 total-order track, whose files are kept in the golden directory). `-Dsh.golden.cases=<regular expression>` runs only the cases whose names match.

When a change alters plans on purpose, regenerate the golden plans instead of editing them.

## Integration

### As a Library

Create and import a jar of the SH Planner System. Once imported, the following methods from the `PlanningServices` object are available for use:

- `planWithProvidedDomainAndProblemInString(domainToBeSolved: String, problemToBeSolved: String, numberOfPlans: Int = 1)`
- `checkProvidedProblemInString(problemToBeChecked: String)`
- `checkProvidedDomainInString(domainToBeChecked: String)`

The domain and the problem are always passed in; SH does not keep a repository of domains.


### As Web Services

The SH Planning System can be deployed as a Web service. Start the Web server by running the `HTTPServer` object. By default, the server is available at `127.0.0.1:9090`. Configure the host and port in `application.conf` as needed.    

#### Available API Endpoints

| Endpoint                                      | Request Type | Body (Text)                                               |
|-----------------------------------------------|--------------|-----------------------------------------------------------|
| `services/status`                             | GET          | Check SH's status                                         |
| `services/syntax-verification/domain`         | POST         | Verify a domain definition                                |
| `services/syntax-verification/problem`        | POST         | Verify a problem definition                               |
| `services/plan-generation/domain-and-problem` | POST         | Plan with domain and problem definitions in string format |


## Changes

See [CHANGELOG.md](CHANGELOG.md).

## Documentation

[See SH's Wiki](https://github.com/PlanX-Universe/sh/wiki/)



## How to Cite

Georgievski, I., Palghadmal, A. V., Alnazer, E., and Aiello, M. SH: Service-oriented HTN Planning system for real-world domains. *SoftwareX*, 27: 101779. 2024.



## Relevant Literature:

1. Georgievski, I. Coordinating services embedded everywhere via hierarchical planning. Ph.D. Thesis, University of Groningen, October 2015.

2. Georgievski, I. and Aiello, M. HTN planning: Overview, comparison, and beyond. *Artificial Intelligence*, 222(0): 124-156. 2015.

3. Georgievski, I., Nguyen, T. A., Nizamic, F., Setz, B., Lazovik, A., and Aiello, M. Planning meets activity recognition: Service coordination for intelligent buildings. *Pervasive and Mobile Computing*, 38(1): 110–139. 2017.

4. Georgievski, I., Nizamic, F., Lazovik, A., and Aiello, M. Cloud Ready Applications Composed via HTN Planning. In *IEEE International Conference on Service Oriented Computing and Applications*, pages 23–33, 2017.
