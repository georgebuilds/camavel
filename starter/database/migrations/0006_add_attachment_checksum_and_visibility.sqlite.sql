CREATE TABLE post_attachments_new (
  id                TEXT PRIMARY KEY,
  post_id           TEXT NOT NULL REFERENCES posts(id) ON DELETE CASCADE,
  storage_key       TEXT NOT NULL CONSTRAINT post_attachments_storage_key_key UNIQUE,
  original_filename TEXT NOT NULL,
  mime_type         TEXT NOT NULL,
  byte_size         INTEGER NOT NULL CONSTRAINT post_attachments_byte_size_chk
                      CHECK (byte_size > 0),
  created_at        TEXT NOT NULL DEFAULT (strftime('%Y-%m-%dT%H:%M:%fZ', 'now')),
  sha256_hex        TEXT NOT NULL CONSTRAINT post_attachments_sha256_hex_chk
                      CHECK (length(sha256_hex) = 64 AND sha256_hex NOT GLOB '*[^0-9a-f]*'),
  visibility        TEXT NOT NULL DEFAULT 'team' CONSTRAINT post_attachments_visibility_chk
                      CHECK (visibility IN ('private', 'team')),
  uploaded_by       TEXT REFERENCES users(id) ON DELETE SET NULL
);

INSERT INTO post_attachments_new (
  id, post_id, storage_key, original_filename, mime_type, byte_size, created_at,
  sha256_hex, visibility, uploaded_by
)
SELECT
  pa.id,
  pa.post_id,
  pa.storage_key,
  pa.original_filename,
  pa.mime_type,
  pa.byte_size,
  pa.created_at,
  'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855',
  'team',
  p.author_id
FROM post_attachments pa
JOIN posts p ON p.id = pa.post_id;

DROP TABLE post_attachments;

ALTER TABLE post_attachments_new RENAME TO post_attachments;

CREATE INDEX idx_post_attachments_post_id
  ON post_attachments (post_id);

CREATE INDEX idx_post_attachments_uploaded_by
  ON post_attachments (uploaded_by);
