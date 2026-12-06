<script setup lang="ts">
import { ref } from 'vue'

interface SliceTab {
  id: string
  label: string
  path: string
  summary: string
  code: string
}

const tabs: SliceTab[] = [
  {
    id: 'route',
    label: '1. shared/web_paths.ml',
    path: 'starter/shared/web_paths.ml',
    summary:
      'Dual-mode Stdlib-only GADT routes compile on both native OCaml and Melange. Access tiers are part of the route type.',
    code: `open Camavel_shared.Route

let post_id_param = Param.id ~name:"post_id" (module Ids.Post_id)

let posts_edit =
  make ~name:"posts.edit" ~group:Group.Web ~meth:Method.GET
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param / "edit")

let posts_update =
  make ~name:"posts.update" ~group:Group.Web ~meth:Method.PATCH
    ~access:Auth.Authenticated
    Path.(s "posts" /: post_id_param)`,
  },
  {
    id: 'contract',
    label: '2. shared/posts_contract.ml',
    path: 'starter/shared/posts_contract.ml',
    summary:
      'One reified Contract.t drives Yojson codecs, generated TypeScript interfaces, 3-state Patch updates, and $bigint preservation.',
    code: `let update_post_input =
  Contract.object_ ~name:"UpdatePostInput"
    (Contract.Obj.make (fun title slug subtitle body version ->
         { title; slug; subtitle; body; version })
    |> Contract.Obj.patch_field "title" Contract.string
         (fun (i : update_post_input) -> i.title)
    |> Contract.Obj.patch_field "slug" Contract.string
         (fun (i : update_post_input) -> i.slug)
    |> Contract.Obj.patch_field "subtitle" Contract.string
         (fun (i : update_post_input) -> i.subtitle)
    |> Contract.Obj.patch_field "body" Contract.string
         (fun (i : update_post_input) -> i.body)
    |> Contract.Obj.field "version" Contract.int32_count
         (fun (i : update_post_input) -> i.version))`,
  },
  {
    id: 'controller',
    label: '3. app/services/publishing_service.ml',
    path: 'starter/app/services/publishing_service.ml',
    summary:
      'Direct-style Eio services re-verify Camavel.Gate policies inside Tx.t, apply constant-shape Patch_sql updates with 409 version checks, and enqueue jobs atomically.',
    code: `let update_post ~clock ~db ~principal ~active_team ~post_id (patch : Domain.Posts.validated_patch) =
  Camavel_db.Tx.transaction db (fun tx ->
      match Models.Publishing.find_post_tx tx post_id with
      | None -> Error \`Not_found
      | Some post -> (
          match Camavel.Gate.authorize (Policies.Post_policy.update ~principal ~active_team post) with
          | Error err -> Error (\`Forbidden err)
          | Ok () ->
              let now_iso = Domain.Posts.now_rfc3339_utc (Eio.Time.now clock) in
              Models.Publishing.update_post_tx tx ~now_iso ~post_id patch))`,
  },
  {
    id: 'vue',
    label: '4. Edit.vue',
    path: 'starter/resources/js/pages/Posts/Edit.vue',
    summary:
      'Generated types.ts, patch.ts, and routes.ts keep Vue 3 SFC props, 3-state clear/keep/set forms, and URLs checked by vue-tsc.',
    code: `const props = defineProps<PostsEditProps>();
const form = usePatchForm<
  { title: string; subtitle: string; body: string },
  { version: number }
>(["title", "subtitle", "body"], { version: props.post.version });

function clearSubtitle() {
  form.clearField("subtitle");
}

function submitUpdate() {
  form.submit("patch", props.update_url, {
    errorBag: "postEdit",
    preserveScroll: true,
    preserveState: true,
  });
}`,
  },
]

const activeId = ref<string>(tabs[0].id)

function selectTab(id: string) {
  activeId.value = id
}

function onKeydown(event: KeyboardEvent, index: number) {
  if (event.key === 'ArrowRight') {
    event.preventDefault()
    activeId.value = tabs[(index + 1) % tabs.length].id
  } else if (event.key === 'ArrowLeft') {
    event.preventDefault()
    activeId.value = tabs[(index - 1 + tabs.length) % tabs.length].id
  }
}
</script>

<template>
  <div class="fw-workbench" data-testid="workbench-tabs">
    <div class="fw-workbench-tabs" role="tablist" aria-label="Starter vertical slice files">
      <button
        v-for="(tab, idx) in tabs"
        :id="`fw-tab-${tab.id}`"
        :key="tab.id"
        type="button"
        role="tab"
        class="fw-workbench-tab"
        :aria-selected="activeId === tab.id ? 'true' : 'false'"
        :aria-controls="`fw-panel-${tab.id}`"
        :tabindex="activeId === tab.id ? 0 : -1"
        @click="selectTab(tab.id)"
        @keydown="onKeydown($event, idx)"
      >
        {{ tab.label }}
      </button>
    </div>

    <div
      v-for="tab in tabs"
      v-show="activeId === tab.id"
      :id="`fw-panel-${tab.id}`"
      :key="tab.id"
      role="tabpanel"
      class="fw-workbench-panel"
      :aria-labelledby="`fw-tab-${tab.id}`"
    >
      <div class="fw-workbench-meta">
        <span class="fw-workbench-path">{{ tab.path }}</span>
        <p class="fw-workbench-summary">{{ tab.summary }}</p>
      </div>
      <pre class="fw-workbench-code"><code>{{ tab.code }}</code></pre>
    </div>
  </div>
</template>
