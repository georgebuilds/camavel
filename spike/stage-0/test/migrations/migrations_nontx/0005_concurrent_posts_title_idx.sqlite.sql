-- laravel-ml: transaction=false
CREATE INDEX IF NOT EXISTS idx_posts_title_concurrent ON posts (title);
