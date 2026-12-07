import { useState, type FormEvent } from "react";
import { Head, Link, router } from "@inertiajs/react";
import type { FormDataConvertible } from "@inertiajs/core";
import type { CreatePostInput, PostsCreateProps } from "../../generated/types.ts";
import { routes } from "../../generated/routes.ts";
import { useErrorBag } from "../../lib/pageHelpers.ts";
import { LayoutShell } from "../../components/LayoutShell.tsx";

export default function PostsCreate(props: PostsCreateProps) {
  const [title, setTitle] = useState("");
  const [slug, setSlug] = useState("");
  const [subtitle, setSubtitle] = useState("");
  const [body, setBody] = useState("");
  const [publishNow, setPublishNow] = useState(false);
  const [processing, setProcessing] = useState(false);

  const postCreateErrors = useErrorBag("postCreate");

  function submitCreate(ev: FormEvent) {
    ev.preventDefault();
    setProcessing(true);
    const payload: CreatePostInput = {
      title,
      slug,
      subtitle: subtitle.trim() === "" ? null : subtitle,
      body,
      publish_now: publishNow,
    };
    router.post(
      props.store_url,
      payload as unknown as Record<string, FormDataConvertible>,
      {
        errorBag: "postCreate",
        preserveScroll: true,
        preserveState: true,
        onFinish: () => {
          setProcessing(false);
        },
      },
    );
  }

  return (
    <div data-page-component="Posts/Create">
      <Head title="Create Post" />
      <LayoutShell
        badge={"Team: " + props.team_slug}
        navLinks={
          <nav className="cm-nav" aria-label="Primary">
            <Link href={routes.postsIndex()} className="cm-nav-link" data-testid="back-to-index">
              Back to posts
            </Link>
          </nav>
        }
      >
        <div className="cm-header-row">
          <h1>Create Post</h1>
        </div>

        <section className="cm-card">
          <form onSubmit={submitCreate} data-testid="create-post-form" noValidate>
            <div className="cm-field">
              <label htmlFor="title" className="cm-label">
                Title
              </label>
              <input
                id="title"
                type="text"
                value={title}
                onChange={(ev) => setTitle(ev.target.value)}
                className={"cm-input" + (postCreateErrors.title ? " is-invalid" : "")}
                data-testid="input-title"
              />
              {postCreateErrors.title && (
                <p role="alert" className="cm-field-errors" data-testid="error-title">
                  {postCreateErrors.title}
                </p>
              )}
            </div>

            <div className="cm-field">
              <label htmlFor="slug" className="cm-label">
                Slug
              </label>
              <input
                id="slug"
                type="text"
                value={slug}
                onChange={(ev) => setSlug(ev.target.value)}
                className={"cm-input" + (postCreateErrors.slug ? " is-invalid" : "")}
                placeholder="hello-camavel"
                data-testid="input-slug"
              />
              {postCreateErrors.slug && (
                <p role="alert" className="cm-field-errors" data-testid="error-slug">
                  {postCreateErrors.slug}
                </p>
              )}
            </div>

            <div className="cm-field">
              <label htmlFor="subtitle" className="cm-label">
                Subtitle (optional, max 180 chars)
              </label>
              <input
                id="subtitle"
                type="text"
                value={subtitle}
                onChange={(ev) => setSubtitle(ev.target.value)}
                className={"cm-input" + (postCreateErrors.subtitle ? " is-invalid" : "")}
                data-testid="input-subtitle"
              />
              {postCreateErrors.subtitle && (
                <p role="alert" className="cm-field-errors" data-testid="error-subtitle">
                  {postCreateErrors.subtitle}
                </p>
              )}
            </div>

            <div className="cm-field">
              <label htmlFor="body" className="cm-label">
                Body
              </label>
              <textarea
                id="body"
                rows={6}
                value={body}
                onChange={(ev) => setBody(ev.target.value)}
                className={"cm-textarea" + (postCreateErrors.body ? " is-invalid" : "")}
                data-testid="input-body"
              />
              {postCreateErrors.body && (
                <p role="alert" className="cm-field-errors" data-testid="error-body">
                  {postCreateErrors.body}
                </p>
              )}
            </div>

            <label className="cm-checkbox-row">
              <input
                type="checkbox"
                checked={publishNow}
                onChange={(ev) => setPublishNow(ev.target.checked)}
                data-testid="input-publish-now"
              />
              <span>Publish immediately and enqueue notification job</span>
            </label>

            <div className="cm-actions">
              <button
                type="submit"
                className="cm-btn cm-btn-primary"
                disabled={processing}
                data-testid="submit-create"
              >
                Create post
              </button>
              <Link href={routes.postsIndex()} className="cm-btn cm-btn-secondary">
                Cancel
              </Link>
            </div>
          </form>
        </section>
      </LayoutShell>
    </div>
  );
}
