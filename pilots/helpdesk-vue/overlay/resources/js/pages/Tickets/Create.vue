<script setup lang="ts">
import { computed, ref } from "vue";
import { Link, router, usePage } from "@inertiajs/vue3";
import type { TicketsCreateProps } from "../../generated/types";

const props = defineProps<TicketsCreateProps>();
const page = usePage();

const subject = ref("");
const description = ref("");
const priority = ref<"low" | "normal" | "high" | "urgent">("normal");
const slaDueAt = ref("2026-12-31T23:59:59Z");
const submitting = ref(false);

const ticketCreateErrors = computed(() => {
  const errs = page.props.errors as Record<string, unknown> | undefined;
  const bag = errs?.ticketCreate as Record<string, string> | undefined;
  return bag ?? {};
});

function submitCreate() {
  submitting.value = true;
  router.post(
    props.store_url,
    {
      subject: subject.value,
      description: description.value,
      priority: priority.value,
      sla_due_at: slaDueAt.value,
    },
    {
      errorBag: "ticketCreate",
      preserveScroll: true,
      onFinish: () => {
        submitting.value = false;
      },
    },
  );
}
</script>

<template>
  <div data-page-component="Tickets/Create">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="props.index_url" class="cm-brand">Helpdesk Queue</Link>
          <span class="cm-badge">{{ props.team_name }}</span>
        </div>
        <nav class="cm-nav" aria-label="Primary">
          <Link :href="props.index_url" class="cm-nav-link" data-testid="back-to-tickets">
            Back to queue
          </Link>
        </nav>
      </div>
    </header>

    <main class="cm-shell">
      <div class="cm-header-row">
        <h1>Create Ticket</h1>
      </div>

      <section class="cm-card">
        <form @submit.prevent="submitCreate" data-testid="create-ticket-form" novalidate>
          <div class="cm-field">
            <label for="subject" class="cm-label">Subject</label>
            <input
              id="subject"
              v-model="subject"
              data-testid="input-subject"
              type="text"
              class="cm-input"
              :class="{ 'is-invalid': Boolean(ticketCreateErrors.subject) }"
            />
            <p v-if="ticketCreateErrors.subject" role="alert" class="cm-field-errors" data-testid="error-subject">
              {{ ticketCreateErrors.subject }}
            </p>
          </div>

          <div class="cm-field">
            <label for="description" class="cm-label">Description</label>
            <textarea
              id="description"
              v-model="description"
              data-testid="input-description"
              rows="5"
              class="cm-textarea"
              :class="{ 'is-invalid': Boolean(ticketCreateErrors.description) }"
            />
            <p
              v-if="ticketCreateErrors.description"
              role="alert"
              class="cm-field-errors"
              data-testid="error-description"
            >
              {{ ticketCreateErrors.description }}
            </p>
          </div>

          <div class="cm-field">
            <label for="priority" class="cm-label">Priority</label>
            <select id="priority" v-model="priority" data-testid="input-priority" class="cm-input">
              <option value="low">Low</option>
              <option value="normal">Normal</option>
              <option value="high">High</option>
              <option value="urgent">Urgent</option>
            </select>
          </div>

          <div class="cm-field">
            <label for="sla-due-at" class="cm-label">SLA Due (RFC 3339 UTC)</label>
            <input
              id="sla-due-at"
              v-model="slaDueAt"
              data-testid="input-sla-due-at"
              type="text"
              class="cm-input"
            />
            <p
              v-if="ticketCreateErrors.sla_due_at"
              role="alert"
              class="cm-field-errors"
              data-testid="error-sla-due-at"
            >
              {{ ticketCreateErrors.sla_due_at }}
            </p>
          </div>

          <div class="cm-actions">
            <button
              type="submit"
              class="cm-btn cm-btn-primary"
              :disabled="submitting"
              data-testid="submit-ticket"
            >
              Create ticket
            </button>
          </div>
        </form>
      </section>
    </main>
  </div>
</template>
