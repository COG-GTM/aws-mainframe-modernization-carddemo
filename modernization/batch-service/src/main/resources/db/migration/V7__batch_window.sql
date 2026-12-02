-- s4.6: CLOSEFIL/OPENFIL batch window (architecture.md §8, ADR-0010). One row per flow job instance naming the CICS
-- files CLOSEFIL closed (CEMT SET FILE(...) CLOSED); OPENFIL deletes only its own instance's row, so a file reopens
-- when no flow holds it.
create table batch.batch_window (
    job_instance_id bigint      primary key,
    job_name        varchar(8)  not null,
    files           varchar(8)[] not null,
    closed_at       timestamptz not null default now()
);
