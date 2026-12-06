CREATE TABLE jobs (
  id              BIGSERIAL PRIMARY KEY,
  queue           TEXT NOT NULL DEFAULT 'default',
  job_name        TEXT NOT NULL,
  payload_version INTEGER NOT NULL DEFAULT 1 CHECK (payload_version >= 1),
  payload         JSONB NOT NULL,
  attempts        INTEGER NOT NULL DEFAULT 0 CHECK (attempts >= 0),
  max_attempts    INTEGER NOT NULL DEFAULT 5 CHECK (max_attempts >= 1),
  available_at    TIMESTAMPTZ NOT NULL DEFAULT now(),
  leased_until    TIMESTAMPTZ,
  leased_by       TEXT,
  created_at      TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX jobs_queue_avail_lease_idx
  ON jobs (queue, available_at, leased_until);

CREATE INDEX jobs_claim_ready_idx
  ON jobs (queue, available_at, id)
  WHERE leased_until IS NULL;

CREATE TABLE failed_jobs (
  id              BIGSERIAL PRIMARY KEY,
  original_job_id BIGINT NOT NULL CONSTRAINT failed_jobs_original_job_id_key UNIQUE,
  queue           TEXT NOT NULL,
  job_name        TEXT NOT NULL,
  payload_version INTEGER NOT NULL CHECK (payload_version >= 1),
  payload         JSONB NOT NULL,
  last_error      TEXT NOT NULL,
  failed_at       TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX failed_jobs_failed_at_idx
  ON failed_jobs (failed_at DESC);
