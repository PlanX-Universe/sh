# Golden plans for SH

Reference plans for regression testing of SH. Each case is a domain and a problem, and its plan is SH's
output in IPC format (`Plan.toIPC`). The test re-plans every case and compares the plan with the stored one
byte for byte, so it detects any change to the plans SH finds. SH's search is deterministic.

- `cases.tsv`: one case per line: name, domain, problem, and optionally the loop detection
  (`--loops left`). A path without a prefix is read from `src/test/resources/repository`; `golden:` from
  this folder; `domains:` from a checkout of the repository
  [htn-domains](https://github.com/PlanX-Universe/htn-domains).
- `plans/<name>.ipc.txt`: the expected plan.
- `ipc-hddl/`: the HDDL domains and problems of the IPC cases (Blocksworld, Rover, Satellite and Transport,
  and their extended versions), as used with SH. They come from the IPC HTN tracks; see below.
- `ipc2020/`: domains and problems of the IPC 2020 total-order track used by the `ipc2020__*` cases (copied
  from https://github.com/panda-planner-dev/ipc2020-domains). The files keep the terms of their source.

## Cases

164 cases:

- 70 HPDL cases: the small test domains and the HPDL domains of htn-domains.
- `ipc-hddl__*` (59): the HDDL versions of the 59 IPC problems above. The Transport cases run with
  `--loops left`; without it they do not finish within 60 s in HDDL.
- `ipc2020__*` (35): the problems among the first three of each IPC 2020 total-order domain that SH solves
  within 60 s, 6 of them (Hiking, Transport) with `--loops left`.

Only problems that were solved within 60 s and 1.5 GB heap are included. All HDDL plans were checked with the
IPC verifier (`pandaPIparser -v domain problem plan`) before they were recorded.

## Running

From the root of SH, with a checkout of htn-domains next to it:

    SH_GOLDEN=golden SH_DOMAINS=../htn-domains sbt "testOnly org.planx.sh.GoldenPlanSuite"

(or `-Dsh.golden=golden -Dsh.domains=../htn-domains`). Without `SH_GOLDEN` the test is skipped. The cases
take about one minute. `-Dsh.golden.cases=<regular expression>` runs only the cases whose names match, for
example `^ipc2020`. The CI workflow runs the test against a fixed version of htn-domains.

## Changing the plans

When a change to SH alters plans on purpose, regenerate the plans instead of editing them by hand, and
commit them with the change. When the domain files of htn-domains change, update the version that the CI
workflow checks out.
