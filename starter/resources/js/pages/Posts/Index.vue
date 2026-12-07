<script setup lang="ts">
import { computed } from "vue";
import { Deferred, Link, router, usePage } from "@inertiajs/vue3";
import type { PostsIndexProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<PostsIndexProps>();
const page = usePage();

const flashSuccess = computed(() => {
  const flash = (page as unknown as { flash?: Record<string, unknown> }).flash;
  return typeof flash?.success === "string" ? flash.success : null;
});

const authEmail = computed(() => {
  const auth = page.props.auth as { user?: { email?: string } } | undefined;
  return auth?.user?.email ?? "";
});

interface FeedItem {
  id: number;
  label: string;
}

const hasV3Panel = computed(() => {
  const raw = page as unknown as {
    deferredProps?: Record<string, string[]>;
  };
  return (
    Boolean(raw.deferredProps?.analytics) ||
    page.props.analytics !== undefined ||
    Array.isArray(page.props.feedItems)
  );
});

const deferredAnalytics = computed(() => {
  return page.props.analytics as { views?: number } | undefined;
});

const feedItems = computed(() => {
  return Array.isArray(page.props.feedItems)
    ? (page.props.feedItems as FeedItem[])
    : [];
});

function loadMoreFeed(): void {
  router.get(
    "/__test/v3-props",
    { page: 2 },
    { only: ["feedItems"], preserveState: true, preserveScroll: true },
  );
}

function resetFeed(): void {
  router.reload({
    only: ["feedItems"],
    reset: ["feedItems"],
    data: { page: 1 },
  });
}
</script>

<template>
  <div data-page-component="Posts/Index">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.postsIndex()" class="cm-brand">Camavel Publishing</Link>
          <span class="cm-badge">Inertia v3 + Vue 3</span>
        </div>
        <nav class="cm-nav" aria-label="Primary">
          <Link :href="routes.postsIndex()" class="cm-nav-link is-active">Posts</Link>
          <a :href="props.html_companion_url" class="cm-nav-link" data-testid="html-companion-link">
            HTMX Companion
          </a>
        </nav>
        <span v-if="authEmail" class="cm-principal" data-testid="auth-email">
          {{ authEmail }}
        </span>
      </div>
    </header>

    <main class="cm-shell">
      <div class="cm-header-row">
        <h1>Posts ({{ props.total_count }})</h1>
        <div class="cm-actions">
          <Link :href="props.create_url" class="cm-btn cm-btn-primary" data-testid="create-post-link">
            New post
          </Link>
        </div>
      </div>

      <div v-if="flashSuccess" role="status" class="cm-flash cm-flash-success" data-testid="flash-success">
        {{ flashSuccess }}
      </div>

      <div v-if="props.posts.length === 0" class="cm-card" data-testid="empty-posts">
        <p>No posts have been published yet. Create your first post to begin.</p>
      </div>

      <ul v-else class="cm-post-list" data-testid="posts-list">
        <li v-for="post in props.posts" :key="post.id" class="cm-post-item" :data-post-id="post.id">
          <div>
            <div>
              <strong data-testid="post-title">{{ post.title }}</strong>
              <span v-if="post.subtitle !== null" data-testid="post-subtitle">
                ({{ post.subtitle }})
              </span>
            </div>
            <div class="cm-post-meta">
              <span data-testid="post-slug">{{ post.slug }}</span>
              <span> | </span>
              <span data-testid="post-status">
                {{ post.status.kind === "published" ? `Published ${post.status.published_at}` : "Draft" }}
              </span>
              <span> | v{{ post.version }}</span>
              <span> | rev {{ String(post.revision_seq) }}</span>
            </div>
          </div>
          <Link :href="routes.postsEdit(post.id)" class="cm-btn cm-btn-secondary" data-testid="edit-link">
            Edit
          </Link>
        </li>
      </ul>

      <section v-if="hasV3Panel" class="cm-card" data-testid="v3-deferred-merge-panel">
        <Deferred data="analytics">
          <template #fallback>
            <div data-testid="deferred-fallback">Loading analytics...</div>
          </template>
          <div data-testid="deferred-analytics">
            Views: {{ deferredAnalytics?.views ?? 0 }}
          </div>
        </Deferred>
        <ul data-testid="merged-feed">
          <li v-for="item in feedItems" :key="item.id" data-testid="merged-feed-item">
            {{ item.label }}
          </li>
        </ul>
        <button type="button" data-testid="load-more-feed" @click="loadMoreFeed">
          Load more
        </button>
        <button type="button" data-testid="reset-feed" @click="resetFeed">
          Reset feed
        </button>
      </section>
    </main>
  </div>
</template>
