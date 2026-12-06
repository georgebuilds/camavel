<script setup lang="ts">
import { computed, ref } from "vue";
import { Link, router, usePage } from "@inertiajs/vue3";
import type { CreatePostInput, PostsCreateProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<PostsCreateProps>();
const page = usePage();

const title = ref("");
const slug = ref("");
const subtitle = ref("");
const body = ref("");
const publishNow = ref(false);
const processing = ref(false);

const postCreateErrors = computed(() => {
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.postCreate as Record<string, string> | undefined;
  return bag ?? {};
});

function submitCreate() {
  processing.value = true;
  const payload: CreatePostInput = {
    title: title.value,
    slug: slug.value,
    subtitle: subtitle.value.trim() === "" ? null : subtitle.value,
    body: body.value,
    publish_now: publishNow.value,
  };
  router.post(props.store_url, payload as unknown as Record<string, never>, {
    errorBag: "postCreate",
    preserveScroll: true,
    preserveState: true,
    onFinish: () => {
      processing.value = false;
    },
  });
}
</script>

<template>
  <div data-page-component="Posts/Create">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.postsIndex()" class="cm-brand">Camavel Publishing</Link>
          <span class="cm-badge">Team: {{ props.team_slug }}</span>
        </div>
        <nav class="cm-nav" aria-label="Primary">
          <Link :href="routes.postsIndex()" class="cm-nav-link" data-testid="back-to-index">
            Back to posts
          </Link>
        </nav>
      </div>
    </header>

    <main class="cm-shell">
      <div class="cm-header-row">
        <h1>Create Post</h1>
      </div>

      <section class="cm-card">
        <form @submit.prevent="submitCreate" data-testid="create-post-form" novalidate>
          <div class="cm-field">
            <label for="title" class="cm-label">Title</label>
            <input
              id="title"
              v-model="title"
              type="text"
              class="cm-input"
              :class="{ 'is-invalid': Boolean(postCreateErrors.title) }"
              data-testid="input-title"
            />
            <p v-if="postCreateErrors.title" role="alert" class="cm-field-errors" data-testid="error-title">
              {{ postCreateErrors.title }}
            </p>
          </div>

          <div class="cm-field">
            <label for="slug" class="cm-label">Slug</label>
            <input
              id="slug"
              v-model="slug"
              type="text"
              class="cm-input"
              :class="{ 'is-invalid': Boolean(postCreateErrors.slug) }"
              placeholder="hello-camavel"
              data-testid="input-slug"
            />
            <p v-if="postCreateErrors.slug" role="alert" class="cm-field-errors" data-testid="error-slug">
              {{ postCreateErrors.slug }}
            </p>
          </div>

          <div class="cm-field">
            <label for="subtitle" class="cm-label">Subtitle (optional, max 180 chars)</label>
            <input
              id="subtitle"
              v-model="subtitle"
              type="text"
              class="cm-input"
              :class="{ 'is-invalid': Boolean(postCreateErrors.subtitle) }"
              data-testid="input-subtitle"
            />
            <p
              v-if="postCreateErrors.subtitle"
              role="alert"
              class="cm-field-errors"
              data-testid="error-subtitle"
            >
              {{ postCreateErrors.subtitle }}
            </p>
          </div>

          <div class="cm-field">
            <label for="body" class="cm-label">Body</label>
            <textarea
              id="body"
              v-model="body"
              rows="6"
              class="cm-textarea"
              :class="{ 'is-invalid': Boolean(postCreateErrors.body) }"
              data-testid="input-body"
            />
            <p v-if="postCreateErrors.body" role="alert" class="cm-field-errors" data-testid="error-body">
              {{ postCreateErrors.body }}
            </p>
          </div>

          <label class="cm-checkbox-row">
            <input v-model="publishNow" type="checkbox" data-testid="input-publish-now" />
            <span>Publish immediately and enqueue notification job</span>
          </label>

          <div class="cm-actions">
            <button type="submit" class="cm-btn cm-btn-primary" :disabled="processing" data-testid="submit-create">
              Create post
            </button>
            <Link :href="routes.postsIndex()" class="cm-btn cm-btn-secondary">Cancel</Link>
          </div>
        </form>
      </section>
    </main>
  </div>
</template>
