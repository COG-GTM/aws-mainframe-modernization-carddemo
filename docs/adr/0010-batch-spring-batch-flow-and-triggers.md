# ADR-0010: Batch as Spring Batch jobs in one flow with cron and CLI triggers

## Status
Accepted (plan step s2.1; decision d-scheduler)

## Context
Batch runs as JCL jobs scheduled by Control-M and CA-7 (`app/scheduler`), using GDGs and sequential files. The old
branch had no scheduler and never built TRANBKP/PRTCATBL (prior-work-lessons §8).

## Decision
- batch-service hosts every job; job name = JCL member, step name = JCL step. Jobs use the owning services'
  internal APIs (ADR-0004); the JobRepository lives in schema `batch`.
- Flows mirror the schedules (architecture.md §11): daily backup, daily posting, weekly disclosure refresh, monthly
  interest (INTCALC → COMBTRAN), statements, and a CLI-only golden chain.
- Triggers: Spring `@Scheduled` cron per flow (off in `local`), CLI `--job=NAME` with DD and PARM arguments (exit code
  = return code), and `POST /api/v1/batch/jobs/{name}` for role A.
- Financial and load job instances are keyed by business date (INTCALC by cycle month, matching the account-service
  interest-cycle key, so two PARM-DATEs in one month cannot both charge), so a completed period runs once (L22); relaunching
  a failed or stopped instance with the same parameters restarts it from the last committed chunk (INTCALC instead
  restarts its step from the beginning with the same frozen run timestamp, see architecture.md §5.2); report and extract
  jobs (TRANREPT, PRTCATBL, READ*, CBEXPORT) are keyed by their parameters plus a request id, so same-day requests
  with different windows do not collide. Parameters are resolved once and shared by
  steps (L15). Datasets and GDG generations live on a volume, cataloged in `batch.dataset_generation`, each with an
  explicit record format (L24). CLOSEFIL/OPENFIL set and clear a batch window.

## Consequences
One place to run, schedule and restart batch work. Financial jobs never run from smoke tests by default.
