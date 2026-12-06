<script setup lang="ts">
import { computed, ref, watch } from "vue";
import { Link, usePage } from "@inertiajs/vue3";
import type { PostsEditProps } from "../../generated/types";
import { usePatchForm } from "../../generated/patch";
import { routes } from "../../generated/routes";

const props = defineProps<PostsEditProps>();
const page = usePage();

const titleDraft = ref(props.post.title);
const subtitleDraft = ref(props.post.subtitle ?? "");
const bodyDraft = ref(props.post.body);

const form = usePatchForm<
  { title: string; subtitle: string; body: string },
  { version: number }
>(["title", "subtitle", "body"], {
  version: props.post.version,
});

watch(
  () => props.post,
  (nextPost) => {
    titleDraft.value = nextPost.title;
    subtitleDraft.value = nextPost.subtitle ?? "";
    bodyDraft.value = nextPost.body;
    form.fixed.version = nextPost.version;
    form.keepField("title");
    form.keepField("subtitle");
    form.keepField("body");
  },
);

function onTitleInput(value: string) {
  titleDraft.value = value;
  form.setField("title", value);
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

function submitUpdate() {
  form.submit("patch", props.update_url, {
    errorBag: "postEdit",
    preserveScroll: true,
    preserveState: true,
  });
}

const flashSuccess = computed(() => {
  const flash = (page as unknown as { flash?: Record<string, unknown> }).flash;
  return typeof flash?.success === "string" ? flash.success : null;
});

const postEditErrors = computed(() => {
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.postEdit as Record<string, string> | undefined;
  return bag ?? {};
});

const revisionSeqType = computed(() => typeof props.post.revision_seq);
const revisionSeqString = computed(() => String(props.post.revision_seq));
</script>

<template>
  <main data-page-component="Posts/Edit">
    <nav>
      <Link :href="routes.postsIndex()" data-testid="back-to-index">Back to posts</Link>
    </nav>

    <h1>Edit Post</h1>

    <div v-if="flashSuccess" role="status" data-testid="flash-success">
      {{ flashSuccess }}
    </div>

    <p data-testid="post-version">Version: {{ props.post.version }}</p>
    <p data-testid="post-revision-seq" :data-typeof="revisionSeqType">
      Revision Seq: {{ revisionSeqString }} ({{ revisionSeqType }})
    </p>
    <p data-testid="current-subtitle">
      Current subtitle: {{ props.post.subtitle === null ? "<null>" : props.post.subtitle }}
    </p>

    <form @submit.prevent="submitUpdate" data-testid="edit-post-form">
      <div>
        <label for="title">Title</label>
        <input
          id="title"
          data-testid="input-title"
          type="text"
          :value="titleDraft"
          @input="onTitleInput(($event.target as HTMLInputElement).value)"
        />
        <p v-if="postEditErrors.title" role="alert" data-testid="error-title">
          {{ postEditErrors.title }}
        </p>
      </div>

      <div>
        <label for="subtitle">Subtitle</label>
        <input
          id="subtitle"
          data-testid="input-subtitle"
          type="text"
          :value="subtitleDraft"
          @input="onSubtitleInput(($event.target as HTMLInputElement).value)"
        />
        <button type="button" data-testid="clear-subtitle" @click="clearSubtitle">
          Clear subtitle
        </button>
        <p v-if="postEditErrors.subtitle" role="alert" data-testid="error-subtitle">
          {{ postEditErrors.subtitle }}
        </p>
      </div>

      <div>
        <label for="body">Body</label>
        <textarea
          id="body"
          data-testid="input-body"
          :value="bodyDraft"
          @input="onBodyInput(($event.target as HTMLTextAreaElement).value)"
        />
        <p v-if="postEditErrors.body" role="alert" data-testid="error-body">
          {{ postEditErrors.body }}
        </p>
      </div>

      <button type="submit" :disabled="form.processing.value" data-testid="submit-post">
        Save post
      </button>
    </form>
  </main>
</template>
