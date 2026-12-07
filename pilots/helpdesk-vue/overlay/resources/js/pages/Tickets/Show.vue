<script setup lang="ts">
import { computed, ref, watch } from "vue";
import { Link, router, usePage } from "@inertiajs/vue3";
import type { TicketsShowProps } from "../../generated/types";
import { usePatchForm } from "../../generated/patch";
import { routes } from "../../generated/routes";

const props = defineProps<TicketsShowProps>();
const page = usePage();

const priorityDraft = ref(props.ticket.priority.kind);
const statusDraft = ref(props.ticket.status.kind);
const assigneeDraft = ref(props.ticket.assignee?.id ?? "");
const resolutionDraft = ref(props.ticket.resolution_summary ?? "");

const form = usePatchForm<
  {
    priority: string;
    status: string;
    assignee_id: string;
    resolution_summary: string;
  },
  { version: number }
>(["priority", "status", "assignee_id", "resolution_summary"], {
  version: props.ticket.version,
});

const flashRecord = computed(
  () => (page as unknown as { flash?: Record<string, unknown> }).flash ?? {},
);

const flashSuccess = computed(() =>
  typeof flashRecord.value.success === "string" ? flashRecord.value.success : null,
);

const triageErrors = computed(() => {
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.ticketTriage as Record<string, string> | undefined;
  return bag ?? {};
});

watch(
  () => props.ticket,
  (nextTicket) => {
    priorityDraft.value = nextTicket.priority.kind;
    statusDraft.value = nextTicket.status.kind;
    assigneeDraft.value = nextTicket.assignee?.id ?? "";
    resolutionDraft.value = nextTicket.resolution_summary ?? "";
    form.reloadFromServer(nextTicket.version);
  },
);

function onPriorityChange(value: string) {
  priorityDraft.value = value as typeof priorityDraft.value;
  form.setField("priority", value);
}

function onStatusChange(value: string) {
  statusDraft.value = value as typeof statusDraft.value;
  form.setField("status", value);
}

function onAssigneeChange(value: string) {
  assigneeDraft.value = value;
  if (value === "") {
    form.clearField("assignee_id");
  } else {
    form.setField("assignee_id", value);
  }
}

function clearAssignee() {
  assigneeDraft.value = "";
  form.clearField("assignee_id");
}

function onResolutionInput(value: string) {
  resolutionDraft.value = value;
  form.setField("resolution_summary", value);
}

function clearResolution() {
  resolutionDraft.value = "";
  form.clearField("resolution_summary");
}

function submitTriage() {
  form.submit("patch", props.triage_url, {
    errorBag: "ticketTriage",
    preserveScroll: true,
    preserveState: true,
  });
}

const selectedFile = ref<File | null>(null);
const uploading = ref(false);
const fileInputRef = ref<HTMLInputElement | null>(null);

const attachmentErrors = computed(() => {
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.ticketAttachment as Record<string, string> | undefined;
  return bag ?? {};
});

function onFileChange(event: Event) {
  const input = event.target as HTMLInputElement;
  selectedFile.value = input.files?.[0] ?? null;
}

function submitAttachment() {
  const formData = new FormData();
  if (selectedFile.value) {
    formData.append("file", selectedFile.value);
  }
  uploading.value = true;
  router.post(props.upload_attachment_url, formData, {
    forceFormData: true,
    errorBag: "ticketAttachment",
    preserveScroll: true,
    onSuccess: () => {
      selectedFile.value = null;
      if (fileInputRef.value) {
        fileInputRef.value.value = "";
      }
    },
    onFinish: () => {
      uploading.value = false;
    },
  });
}
</script>

<template>
  <div data-page-component="Tickets/Show">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.ticketsIndex()" class="cm-brand">Helpdesk Queue</Link>
          <span class="cm-badge">{{ props.ticket.team_slug }}</span>
        </div>
        <nav class="cm-nav" aria-label="Primary">
          <Link :href="routes.ticketsIndex()" class="cm-nav-link" data-testid="back-to-tickets">
            Back to queue
          </Link>
        </nav>
      </div>
    </header>

    <main class="cm-shell">
      <div class="cm-header-row">
        <h1 data-testid="ticket-subject">{{ props.ticket.subject }}</h1>
      </div>

      <div v-if="flashSuccess" role="status" class="cm-flash cm-flash-success" data-testid="flash-success">
        {{ flashSuccess }}
      </div>

      <section class="cm-card">
        <p data-testid="ticket-description">{{ props.ticket.description }}</p>
        <p class="cm-post-meta" data-testid="ticket-version">Version: {{ props.ticket.version }}</p>
        <p class="cm-post-meta" data-testid="ticket-status">Status: {{ props.ticket.status.kind }}</p>
        <p class="cm-post-meta" data-testid="ticket-assignee">
          Assignee: {{ props.ticket.assignee ? props.ticket.assignee.email : "Unassigned" }}
        </p>
        <p class="cm-post-meta" data-testid="ticket-resolution">
          Resolution: {{ props.ticket.resolution_summary ?? "<null>" }}
        </p>
        <p class="cm-post-meta" data-testid="ticket-escalation-seq">
          Escalation Seq: {{ String(props.ticket.escalation_seq) }}
        </p>

        <form v-if="props.can_triage" @submit.prevent="submitTriage" data-testid="triage-form" novalidate>
          <div class="cm-field">
            <label for="priority" class="cm-label">Priority</label>
            <select
              id="priority"
              data-testid="select-priority"
              class="cm-input"
              :value="priorityDraft"
              @change="onPriorityChange(($event.target as HTMLSelectElement).value)"
            >
              <option value="low">Low</option>
              <option value="normal">Normal</option>
              <option value="high">High</option>
              <option value="urgent">Urgent</option>
            </select>
          </div>

          <div class="cm-field">
            <label for="status" class="cm-label">Status</label>
            <select
              id="status"
              data-testid="select-status"
              class="cm-input"
              :value="statusDraft"
              @change="onStatusChange(($event.target as HTMLSelectElement).value)"
            >
              <option value="open">Open</option>
              <option value="triaged">Triaged</option>
              <option value="resolved">Resolved</option>
            </select>
          </div>

          <div class="cm-field">
            <label for="assignee" class="cm-label">Assignee</label>
            <div class="cm-actions">
              <select
                id="assignee"
                data-testid="select-assignee"
                class="cm-input"
                :value="assigneeDraft"
                @change="onAssigneeChange(($event.target as HTMLSelectElement).value)"
              >
                <option value="">Unassigned</option>
                <option v-for="agent in props.team_agents" :key="agent.id" :value="agent.id">
                  {{ agent.email }} ({{ agent.role.kind }})
                </option>
              </select>
              <button
                type="button"
                class="cm-btn cm-btn-secondary"
                data-testid="clear-assignee"
                @click="clearAssignee"
              >
                Clear assignee
              </button>
            </div>
            <p v-if="triageErrors.assignee_id" role="alert" class="cm-field-errors" data-testid="error-assignee">
              {{ triageErrors.assignee_id }}
            </p>
          </div>

          <div class="cm-field">
            <label for="resolution" class="cm-label">Resolution Summary</label>
            <div class="cm-actions">
              <input
                id="resolution"
                data-testid="input-resolution"
                type="text"
                class="cm-input"
                :value="resolutionDraft"
                @input="onResolutionInput(($event.target as HTMLInputElement).value)"
              />
              <button
                type="button"
                class="cm-btn cm-btn-secondary"
                data-testid="clear-resolution"
                @click="clearResolution"
              >
                Clear resolution
              </button>
            </div>
          </div>

          <div class="cm-actions">
            <button
              type="submit"
              class="cm-btn cm-btn-primary"
              :disabled="form.processing.value"
              data-testid="submit-triage"
            >
              Save triage
            </button>
          </div>
        </form>
      </section>

      <section class="cm-card" data-testid="ticket-attachments-panel">
        <h2>Evidence Attachments</h2>
        <form @submit.prevent="submitAttachment" data-testid="ticket-attachment-form" novalidate>
          <div class="cm-field">
            <label for="evidence-file" class="cm-label">Upload evidence (up to 5 MiB)</label>
            <input
              ref="fileInputRef"
              id="evidence-file"
              data-testid="input-evidence-file"
              type="file"
              class="cm-input"
              @change="onFileChange"
            />
            <p v-if="attachmentErrors.file" role="alert" class="cm-field-errors" data-testid="error-evidence-file">
              {{ attachmentErrors.file }}
            </p>
          </div>
          <div class="cm-actions">
            <button
              type="submit"
              class="cm-btn cm-btn-primary"
              :disabled="uploading"
              data-testid="submit-evidence"
            >
              Upload evidence
            </button>
          </div>
        </form>

        <p v-if="props.attachments.length === 0" class="cm-post-meta" data-testid="attachments-empty">
          No evidence attached yet.
        </p>

        <ul v-else class="cm-post-list" data-testid="attachments-list">
          <li
            v-for="att in props.attachments"
            :key="att.id"
            class="cm-post-item"
            :data-attachment-id="att.id"
          >
            <div>
              <strong data-testid="attachment-filename">{{ att.original_filename }}</strong>
              <div class="cm-post-meta">
                {{ att.mime_type }} | {{ String(att.byte_size) }} bytes
              </div>
            </div>
            <div class="cm-actions">
              <a :href="att.download_url" class="cm-btn cm-btn-secondary" data-testid="attachment-download">
                Download
              </a>
            </div>
          </li>
        </ul>
      </section>
    </main>
  </div>
</template>
