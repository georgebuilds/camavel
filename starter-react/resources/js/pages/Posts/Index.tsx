import { Head, Link } from "@inertiajs/react";
import type { PostsIndexProps } from "../../generated/types.ts";
import { routes } from "../../generated/routes.ts";
import { useFlashString } from "../../lib/pageHelpers.ts";
import { LayoutShell } from "../../components/LayoutShell.tsx";

export default function PostsIndex(props: PostsIndexProps) {
  const flashSuccess = useFlashString("success");

  return (
    <div data-page-component="Posts/Index">
      <Head title="Posts" />
      <LayoutShell
        badge="Inertia v3 + React"
        navLinks={
          <nav className="cm-nav" aria-label="Primary">
            <Link href={routes.postsIndex()} className="cm-nav-link is-active">
              Posts
            </Link>
            <a
              href={props.html_companion_url}
              className="cm-nav-link"
              data-testid="html-companion-link"
            >
              HTMX Companion
            </a>
          </nav>
        }
      >
        <div className="cm-header-row">
          <h1>Posts ({props.total_count})</h1>
          <div className="cm-actions">
            <Link
              href={props.create_url}
              className="cm-btn cm-btn-primary"
              data-testid="create-post-link"
            >
              New post
            </Link>
          </div>
        </div>

        {flashSuccess && (
          <div role="status" className="cm-flash cm-flash-success" data-testid="flash-success">
            {flashSuccess}
          </div>
        )}

        {props.posts.length === 0 ? (
          <div className="cm-card" data-testid="empty-posts">
            <p>No posts have been published yet. Create your first post to begin.</p>
          </div>
        ) : (
          <ul className="cm-post-list" data-testid="posts-list">
            {props.posts.map((post) => (
              <li key={post.id} className="cm-post-item" data-post-id={post.id}>
                <div>
                  <div>
                    <strong data-testid="post-title">{post.title}</strong>
                    {post.subtitle !== null && (
                      <span data-testid="post-subtitle"> ({post.subtitle})</span>
                    )}
                  </div>
                  <div className="cm-post-meta">
                    <span data-testid="post-slug">{post.slug}</span>
                    <span> | </span>
                    <span data-testid="post-status">
                      {post.status.kind === "published"
                        ? `Published ${post.status.published_at}`
                        : "Draft"}
                    </span>
                    <span> | v{post.version}</span>
                    <span> | rev {String(post.revision_seq)}</span>
                  </div>
                </div>
                <Link
                  href={routes.postsEdit(post.id)}
                  className="cm-btn cm-btn-secondary"
                  data-testid="edit-link"
                >
                  Edit
                </Link>
              </li>
            ))}
          </ul>
        )}
      </LayoutShell>
    </div>
  );
}
