<script setup lang="ts">
import { computed } from "vue";
import { Link, usePage } from "@inertiajs/vue3";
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
</script>

<template>
  <main data-page-component="Posts/Index">
    <header>
      <h1>Posts ({{ props.total_count }})</h1>
      <p v-if="authEmail" data-testid="auth-email">Signed in as {{ authEmail }}</p>
    </header>

    <div v-if="flashSuccess" role="status" data-testid="flash-success">
      {{ flashSuccess }}
    </div>

    <ul data-testid="posts-list">
      <li v-for="post in props.posts" :key="post.id" :data-post-id="post.id">
        <strong data-testid="post-title">{{ post.title }}</strong>
        <span v-if="post.subtitle !== null" data-testid="post-subtitle">
          ({{ post.subtitle }})
        </span>
        <span data-testid="post-status">
          {{ post.status.kind === "published" ? `Published ${post.status.published_at}` : "Draft" }}
        </span>
        <Link :href="routes.postsEdit(post.id)" data-testid="edit-link">Edit</Link>
      </li>
    </ul>
  </main>
</template>
