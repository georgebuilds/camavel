import { useEffect, useState, type FormEvent } from "react";
import { Head, Link } from "@inertiajs/react";
import type { PostsEditProps } from "../../generated/types.ts";
import { routes } from "../../generated/routes.ts";
import { usePatchForm } from "../../lib/usePatchForm.ts";
import { useConflictFlash, useErrorBag, useFlashString } from "../../lib/pageHelpers.ts";
import { LayoutShell } from "../../components/LayoutShell.tsx";
import { AttachmentPanel } from "../../components/AttachmentPanel.tsx";

const EDIT_PATCH_KEYS = ["title", "slug", "subtitle", "body"] as const;

export default function PostsEdit(props: PostsEditProps) {
  const [titleDraft, setTitleDraft] = useState(props.post.title);
  const [slugDraft, setSlugDraft] = useState(props.post.slug);
  const [subtitleDraft, setSubtitleDraft] = useState(props.post.subtitle ?? "");
  const [bodyDraft, setBodyDraft] = useState(props.post.body);

  const form = usePatchForm<
    { title: string; slug: string; subtitle: string; body: string },
    { version: number }
  >(EDIT_PATCH_KEYS, { version: props.post.version });

  const flashSuccess = useFlashString("success");
  const conflictFlash = useConflictFlash();
  const postEditErrors = useErrorBag("postEdit");
  const hasConflict = Boolean(postEditErrors.version || conflictFlash);

  useEffect(() => {
    if (hasConflict) {
      return;
    }
    setTitleDraft(props.post.title);
    setSlugDraft(props.post.slug);
    setSubtitleDraft(props.post.subtitle ?? "");
    setBodyDraft(props.post.body);
    form.reloadFromServer(props.post.version);
  }, [props.post, hasConflict, form.reloadFromServer]);

  function onTitleInput(value: string) {
    setTitleDraft(value);
    form.setField("title", value);
  }

  function onSlugInput(value: string) {
    setSlugDraft(value);
    form.setField("slug", value);
  }

  function onSubtitleInput(value: string) {
    setSubtitleDraft(value);
    form.setField("subtitle", value);
  }

  function clearSubtitle() {
    setSubtitleDraft("");
    form.clearField("subtitle");
  }

  function onBodyInput(value: string) {
    setBodyDraft(value);
    form.setField("body", value);
  }

  function discardAndReload() {
    setTitleDraft(props.post.title);
    setSlugDraft(props.post.slug);
    setSubtitleDraft(props.post.subtitle ?? "");
    setBodyDraft(props.post.body);
    form.reloadFromServer(props.post.version);
  }

  function submitUpdate(ev?: FormEvent) {
    ev?.preventDefault();
    form.submit("patch", props.update_url, {
      errorBag: "postEdit",
      preserveScroll: true,
      preserveState: true,
    });
  }

  function rebaseAndSubmit() {
    const targetVersion = conflictFlash?.actualVersion ?? props.post.version;
    form.rebaseVersion(targetVersion);
    submitUpdate();
  }

  const revisionSeqType = typeof props.post.revision_seq;
  const revisionSeqString = String(props.post.revision_seq);

  return (
    <div data-page-component="Posts/Edit">
      <Head title={"Edit " + props.post.title} />
      <LayoutShell
        badge="3-State Patch"
        navLinks={
          <nav className="cm-nav" aria-label="Primary">
            <Link href={routes.postsIndex()} className="cm-nav-link" data-testid="back-to-index">
              Back to posts
            </Link>
            <a
              href={routes.htmlPostsEdit(props.post.id)}
              className="cm-nav-link"
              data-testid="htmx-edit-link"
            >
              Open in HTMX
            </a>
          </nav>
        }
      >
        <div className="cm-header-row">
          <h1>Edit Post</h1>
        </div>

        {flashSuccess && (
          <div role="status" className="cm-flash cm-flash-success" data-testid="flash-success">
            {flashSuccess}
          </div>
        )}

        {hasConflict && (
          <div role="alert" className="cm-error-summary" data-testid="error-version">
            <p>{postEditErrors.version || "This post was updated in another session."}</p>
            {conflictFlash && (
              <p className="cm-post-meta" data-testid="conflict-versions">
                Expected version {conflictFlash.expectedVersion}, current server version{" "}
                {conflictFlash.actualVersion}.
              </p>
            )}
            <div className="cm-actions">
              <button
                type="button"
                className="cm-btn cm-btn-secondary"
                data-testid="discard-and-reload"
                onClick={discardAndReload}
              >
                Discard my changes and reload
              </button>
              <button
                type="button"
                className="cm-btn cm-btn-primary"
                data-testid="rebase-and-submit"
                onClick={rebaseAndSubmit}
              >
                Apply my changes on top of v{conflictFlash?.actualVersion ?? props.post.version}
              </button>
            </div>
          </div>
        )}

        <section className="cm-card">
          <p className="cm-post-meta" data-testid="post-version">
            Version: {props.post.version}
          </p>
          <p
            className="cm-post-meta"
            data-testid="post-revision-seq"
            data-typeof={revisionSeqType}
          >
            Revision Seq: {revisionSeqString} ({revisionSeqType})
          </p>
          <p className="cm-post-meta" data-testid="current-subtitle">
            Current subtitle: {props.post.subtitle === null ? "<null>" : props.post.subtitle}
          </p>

          <form onSubmit={submitUpdate} data-testid="edit-post-form" noValidate>
            <div className="cm-field">
              <label htmlFor="title" className="cm-label">
                Title
              </label>
              <input
                id="title"
                data-testid="input-title"
                type="text"
                className={"cm-input" + (postEditErrors.title ? " is-invalid" : "")}
                value={titleDraft}
                onChange={(ev) => onTitleInput(ev.target.value)}
              />
              {postEditErrors.title && (
                <p role="alert" className="cm-field-errors" data-testid="error-title">
                  {postEditErrors.title}
                </p>
              )}
            </div>

            <div className="cm-field">
              <label htmlFor="slug" className="cm-label">
                Slug
              </label>
              <input
                id="slug"
                data-testid="input-slug"
                type="text"
                className={"cm-input" + (postEditErrors.slug ? " is-invalid" : "")}
                value={slugDraft}
                onChange={(ev) => onSlugInput(ev.target.value)}
              />
              {postEditErrors.slug && (
                <p role="alert" className="cm-field-errors" data-testid="error-slug">
                  {postEditErrors.slug}
                </p>
              )}
            </div>

            <div className="cm-field">
              <label htmlFor="subtitle" className="cm-label">
                Subtitle (optional)
              </label>
              <div className="cm-actions">
                <input
                  id="subtitle"
                  data-testid="input-subtitle"
                  type="text"
                  className={"cm-input" + (postEditErrors.subtitle ? " is-invalid" : "")}
                  value={subtitleDraft}
                  onChange={(ev) => onSubtitleInput(ev.target.value)}
                />
                <button
                  type="button"
                  className="cm-btn cm-btn-secondary"
                  data-testid="clear-subtitle"
                  onClick={clearSubtitle}
                >
                  Clear subtitle
                </button>
              </div>
              {postEditErrors.subtitle && (
                <p role="alert" className="cm-field-errors" data-testid="error-subtitle">
                  {postEditErrors.subtitle}
                </p>
              )}
            </div>

            <div className="cm-field">
              <label htmlFor="body" className="cm-label">
                Body
              </label>
              <textarea
                id="body"
                data-testid="input-body"
                rows={6}
                className={"cm-textarea" + (postEditErrors.body ? " is-invalid" : "")}
                value={bodyDraft}
                onChange={(ev) => onBodyInput(ev.target.value)}
              />
              {postEditErrors.body && (
                <p role="alert" className="cm-field-errors" data-testid="error-body">
                  {postEditErrors.body}
                </p>
              )}
            </div>

            <div className="cm-actions">
              <button
                type="submit"
                className="cm-btn cm-btn-primary"
                disabled={form.processing}
                data-testid="submit-post"
              >
                Save post
              </button>
            </div>
          </form>
        </section>

        <AttachmentPanel
          postId={props.post.id}
          attachments={props.attachments}
          uploadUrl={props.upload_attachment_url}
        />
      </LayoutShell>
    </div>
  );
}
