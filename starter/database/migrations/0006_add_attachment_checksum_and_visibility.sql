ALTER TABLE post_attachments
  ADD COLUMN sha256_hex TEXT NOT NULL
    DEFAULT 'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855'
    CONSTRAINT post_attachments_sha256_hex_chk
      CHECK (sha256_hex ~ '^[0-9a-f]{64}$'),
  ADD COLUMN visibility TEXT NOT NULL
    DEFAULT 'team'
    CONSTRAINT post_attachments_visibility_chk
      CHECK (visibility IN ('private', 'team')),
  ADD COLUMN uploaded_by UUID REFERENCES users(id) ON DELETE SET NULL;

UPDATE post_attachments
SET uploaded_by = posts.author_id
FROM posts
WHERE post_attachments.post_id = posts.id
  AND post_attachments.uploaded_by IS NULL;

ALTER TABLE post_attachments
  ALTER COLUMN sha256_hex DROP DEFAULT;

CREATE INDEX idx_post_attachments_uploaded_by
  ON post_attachments (uploaded_by);
