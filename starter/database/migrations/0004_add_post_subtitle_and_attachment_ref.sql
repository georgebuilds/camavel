ALTER TABLE posts
  ADD COLUMN subtitle TEXT
  CONSTRAINT posts_subtitle_len_chk
    CHECK (subtitle IS NULL OR (length(btrim(subtitle)) >= 1 AND length(btrim(subtitle)) <= 180));

CREATE TABLE post_attachments (
  id                UUID PRIMARY KEY,
  post_id           UUID NOT NULL REFERENCES posts(id) ON DELETE CASCADE,
  storage_key       TEXT NOT NULL CONSTRAINT post_attachments_storage_key_key UNIQUE,
  original_filename TEXT NOT NULL,
  mime_type         TEXT NOT NULL,
  byte_size         BIGINT NOT NULL CONSTRAINT post_attachments_byte_size_chk
                      CHECK (byte_size > 0),
  created_at        TIMESTAMPTZ NOT NULL DEFAULT now()
);

CREATE INDEX idx_post_attachments_post_id ON post_attachments (post_id);
