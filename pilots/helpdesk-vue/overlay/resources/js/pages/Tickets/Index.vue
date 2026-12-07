<script setup lang="ts">
import { Link } from "@inertiajs/vue3";
import type { TicketsIndexProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<TicketsIndexProps>();
</script>

<template>
  <div data-page-component="Tickets/Index">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.ticketsIndex()" class="cm-brand">Helpdesk Queue</Link>
          <span class="cm-badge" data-testid="team-name">{{ props.team_name }}</span>
        </div>
        <nav class="cm-nav" aria-label="Primary">
          <Link :href="props.create_url" class="cm-btn cm-btn-primary" data-testid="create-ticket-link">
            New Ticket
          </Link>
        </nav>
      </div>
    </header>

    <main class="cm-shell">
      <div class="cm-header-row">
        <h1>{{ props.team_name }} Tickets</h1>
      </div>

      <section class="cm-card">
        <p v-if="props.tickets.length === 0" class="cm-post-meta" data-testid="tickets-empty">
          No tickets in this queue.
        </p>

        <ul v-else class="cm-post-list" data-testid="tickets-list">
          <li
            v-for="ticket in props.tickets"
            :key="ticket.id"
            class="cm-post-item"
            :data-ticket-id="ticket.id"
          >
            <div>
              <Link
                :href="routes.ticketsShow(ticket.id)"
                class="cm-brand"
                data-testid="ticket-subject"
              >
                {{ ticket.subject }}
              </Link>
              <div class="cm-post-meta" data-testid="ticket-meta">
                Priority: {{ ticket.priority.kind }} | Status: {{ ticket.status.kind }} |
                Assignee: {{ ticket.assignee ? ticket.assignee.email : "Unassigned" }} |
                Escalation: <span data-testid="ticket-escalation-seq">{{ String(ticket.escalation_seq) }}</span>
              </div>
            </div>
            <div class="cm-actions">
              <Link :href="routes.ticketsShow(ticket.id)" class="cm-btn cm-btn-secondary">
                Triage
              </Link>
            </div>
          </li>
        </ul>
      </section>
    </main>
  </div>
</template>
