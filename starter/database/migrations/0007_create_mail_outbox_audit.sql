CREATE TABLE mail_outbox_audit (
  id                  BIGSERIAL PRIMARY KEY,
  job_id              BIGINT NOT NULL CONSTRAINT mail_outbox_audit_job_id_key UNIQUE,
  mailable_name       TEXT NOT NULL,
  queue               TEXT NOT NULL DEFAULT 'mail',
  payload_version     INTEGER NOT NULL DEFAULT 1
                        CONSTRAINT mail_outbox_audit_payload_ver_chk CHECK (payload_version >= 1),
  idempotency_key     TEXT CONSTRAINT mail_outbox_audit_idempotency_key_key UNIQUE,
  recipient_to        TEXT NOT NULL,
  subject             TEXT NOT NULL,
  status              TEXT NOT NULL DEFAULT 'queued'
                        CONSTRAINT mail_outbox_audit_status_chk
                        CHECK (status IN ('queued', 'sent', 'failed')),
  driver              TEXT,
  provider_message_id TEXT,
  last_error          TEXT,
  queued_at           TIMESTAMPTZ NOT NULL DEFAULT now(),
  sent_at             TIMESTAMPTZ
);

CREATE INDEX idx_mail_outbox_audit_status_queued
  ON mail_outbox_audit (status, queued_at DESC);

CREATE INDEX idx_mail_outbox_audit_mailable_queued
  ON mail_outbox_audit (mailable_name, queued_at DESC);
