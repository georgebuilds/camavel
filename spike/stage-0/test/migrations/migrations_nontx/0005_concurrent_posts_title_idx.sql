-- laravel-ml: transaction=false
CREATE INDEX CONCURRENTLY IF NOT EXISTS idx_posts_title_concurrent ON posts (title);
