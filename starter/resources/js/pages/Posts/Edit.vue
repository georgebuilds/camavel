<script setup lang="ts">
import { computed, ref, watch } from "vue";
import { Link, usePage } from "@inertiajs/vue3";
import type { PostsEditProps } from "../../generated/types";
import { usePatchForm, type VersionConflictFlash } from "../../generated/patch";
import { routes } from "../../generated/routes";

const props = defineProps<PostsEditProps>();
const page = usePage();

const titleDraft = ref(props.post.title);
const slugDraft = ref(props.post.slug);
const subtitleDraft = ref(props.post.subtitle ?? "");
const bodyDraft = ref(props.post.body);

const form = usePatchForm<
  { title: string; slug: string; subtitle: string; body: string },
  { version: number }
>(["title", "slug", "subtitle", "body"], {
  version: props.post.version,
});

const flashRecord = computed(
  () => (page as unknown as { flash?: Record<string, unknown> }).flash ?? {},
);

const flashSuccess = computed(() =>
  typeof flashRecord.value.success === "string" ? flashRecord.value.success : null,
);

const conflictFlash = computed<VersionConflictFlash | null>(() => {
  const raw = flashRecord.value.conflict as Partial<VersionConflictFlash> | undefined;
  if (
    raw &&
    typeof raw.resource === "string" &&
    typeof raw.id === "string" &&
    typeof raw.expectedVersion === "number" &&
    typeof raw.actualVersion === "number"
  ) {
    return {
      resource: raw.resource,
      id: raw.id,
      expectedVersion: raw.expectedVersion,
      actualVersion: raw.actualVersion,
    };
  }
  return null;
});

const postEditErrors = computed(() => {
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.postEdit as Record<string, string> | undefined;
  return bag ?? {};
});

const hasConflict = computed(
  () => Boolean(postEditErrors.value.version || conflictFlash.value),
);

watch(
  () => props.post,
  (nextPost) => {
    if (hasConflict.value) {
      return;
    }
    titleDraft.value = nextPost.title;
    slugDraft.value = nextPost.slug;
    subtitleDraft.value = nextPost.subtitle ?? "";
    bodyDraft.value = nextPost.body;
    form.reloadFromServer(nextPost.version);
  },
);

function onTitleInput(value: string) {
  titleDraft.value = value;
  form.setField("title", value);
}

function onSlugInput(value: string) {
  slugDraft.value = value;
  form.setField("slug", value);
}

function onSubtitleInput(value: string) {
  subtitleDraft.value = value;
  form.setField("subtitle", value);
}

function clearSubtitle() {
  subtitleDraft.value = "";
  form.clearField("subtitle");
}

function onBodyInput(value: string) {
  bodyDraft.value = value;
  form.setField("body", value);
}

function discardAndReload() {
  titleDraft.value = props.post.title;
  slugDraft.value = props.post.slug;
  subtitleDraft.value = props.post.subtitle ?? "";
  bodyDraft.value = props.post.body;
  form.reloadFromServer(props.post.version);
}

function rebaseAndSubmit() {
  const targetVersion = conflictFlash.value?.actualVersion ?? props.post.version;
  form.rebaseVersion(targetVersion);
  submitUpdate();
}

function submitUpdate() {
  form.submit("patch", props.update_url, {
    errorBag: "postEdit",
    preserveScroll: true,
    preserveState: true,
  });
}

const revisionSeqType = computed(() => typeof props.post.revision_seq);
const revisionSeqString = computed(() => String(props.post.revision_seq));
</script>

<template>
  <div data-page-component="Posts/Edit">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.postsIndex()" class="cm-brand">Camavel Publishing</Link>
          <span class="cm-badge">3-State Patch</span>
        </div>
        <nav class="cm-nav" aria-label="Primary">
          <Link :href="routes.postsIndex()" class="cm-nav-link" data-testid="back-to-index">
            Back to posts
          </Link>
          <a :href="routes.htmlPostsEdit(props.post.id)" class="cm-nav-link" data-testid="htmx-edit-link">
            Open in HTMX
          </a>
        </nav>
      </div>
    </header>

    <main class="cm-shell">
      <div class="cm-header-row">
        <h1>Edit Post</h1>
      </div>

      <div v-if="flashSuccess" role="status" class="cm-flash cm-flash-success" data-testid="flash-success">
        {{ flashSuccess }}
      </div>

      <div v-if="hasConflict" role="alert" class="cm-error-summary" data-testid="error-version">
        <p>{{ postEditErrors.version || "This post was updated in another session." }}</p>
        <p v-if="conflictFlash" class="cm-post-meta" data-testid="conflict-versions">
          Expected version {{ conflictFlash.expectedVersion }}, current server version {{ conflictFlash.actualVersion }}.
        </p>
        <div class="cm-actions">
          <button
            type="button"
            class="cm-btn cm-btn-secondary"
            data-testid="discard-and-reload"
            @click="discardAndReload"
          >
            Discard my changes and reload
          </button>
          <button
            type="button"
            class="cm-btn cm-btn-primary"
            data-testid="rebase-and-submit"
            @click="rebaseAndSubmit"
          >
            Apply my changes on top of v{{ conflictFlash?.actualVersion ?? props.post.version }}
          </button>
        </div>
      </div>

      <section class="cm-card">
        <p class="cm-post-meta" data-testid="post-version">Version: {{ props.post.version }}</p>
        <p class="cm-post-meta" data-testid="post-revision-seq" :data-typeof="revisionSeqType">
          Revision Seq: {{ revisionSeqString }} ({{ revisionSeqType }})
        </p>
        <p class="cm-post-meta" data-testid="current-subtitle">
          Current subtitle: {{ props.post.subtitle === null ? "<null>" : props.post.subtitle }}
        </p>

        <form @submit.prevent="submitUpdate" data-testid="edit-post-form" novalidate>
          <div class="cm-field">
            <label for="title" class="cm-label">Title</label>
            <input
              id="title"
              data-testid="input-title"
              type="text"
              class="cm-input"
              :class="{ 'is-invalid': Boolean(postEditErrors.title) }"
              :value="titleDraft"
              @input="onTitleInput(($event.target as HTMLInputElement).value)"
            />
            <p v-if="postEditErrors.title" role="alert" class="cm-field-errors" data-testid="error-title">
              {{ postEditErrors.title }}
            </p>
          </div>

          <div class="cm-field">
            <label for="slug" class="cm-label">Slug</label>
            <input
              id="slug"
              data-testid="input-slug"
              type="text"
              class="cm-input"
              :class="{ 'is-invalid': Boolean(postEditErrors.slug) }"
              :value="slugDraft"
              @input="onSlugInput(($event.target as HTMLInputElement).value)"
            />
            <p v-if="postEditErrors.slug" role="alert" class="cm-field-errors" data-testid="error-slug">
              {{ postEditErrors.slug }}
            </p>
          </div>

          <div class="cm-field">
            <label for="subtitle" class="cm-label">Subtitle (optional)</label>
            <div class="cm-actions">
              <input
                id="subtitle"
                data-testid="input-subtitle"
                type="text"
                class="cm-input"
                :class="{ 'is-invalid': Boolean(postEditErrors.subtitle) }"
                :value="subtitleDraft"
                @input="onSubtitleInput(($event.target as HTMLInputElement).value)"
              />
              <button
                type="button"
                class="cm-btn cm-btn-secondary"
                data-testid="clear-subtitle"
                @click="clearSubtitle"
              >
                Clear subtitle
              </button>
            </div>
            <p
              v-if="postEditErrors.subtitle"
              role="alert"
              class="cm-field-errors"
              data-testid="error-subtitle"
            >
              {{ postEditErrors.subtitle }}
            </p>
          </div>

          <div class="cm-field">
            <label for="body" class="cm-label">Body</label>
            <textarea
              id="body"
              data-testid="input-body"
              rows="6"
              class="cm-textarea"
              :class="{ 'is-invalid': Boolean(postEditErrors.body) }"
              :value="bodyDraft"
              @input="onBodyInput(($event.target as HTMLTextAreaElement).value)"
            />
            <p v-if="postEditErrors.body" role="alert" class="cm-field-errors" data-testid="error-body">
              {{ postEditErrors.body }}
            </p>
          </div>

          <div class="cm-actions">
            <button
              type="submit"
              class="cm-btn cm-btn-primary"
              :disabled="form.processing.value"
              data-testid="submit-post"
            >
              Save post
            </button>
          </div>
        </form>
      </section>
    </main>
  </div>
</template>
