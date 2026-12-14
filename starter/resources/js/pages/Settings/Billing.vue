<script setup lang="ts">
import { computed, ref, watch } from "vue";
import { Link, router, usePage } from "@inertiajs/vue3";
import type { BillingSettingsProps } from "../../generated/types";
import { routes } from "../../generated/routes";

const props = defineProps<BillingSettingsProps>();
const page = usePage();

const seatQuantity = ref<number>(props.subscription?.quantity ?? 1);
const busy = ref(false);

watch(
  () => props.subscription?.quantity,
  (next) => {
    if (typeof next === "number" && next >= 1) {
      seatQuantity.value = next;
    }
  },
);

const authEmail = computed(() => {
  const auth = page.props.auth as { user?: { email?: string } } | undefined;
  return auth?.user?.email ?? "";
});

const stateKind = computed(() => props.state.kind);

const stateBadgeLabel = computed(() => {
  switch (stateKind.value) {
    case "active":
      return "Active";
    case "trialing":
      return "Trialing";
    case "confirming":
      return "Pending webhook";
    case "past_due":
      return "Past due";
    case "grace":
      return "Grace period";
    case "empty":
      return "Hosted Checkout";
  }
});

const paymentMethodLabel = computed(() => {
  const pm = props.payment_method;
  if (!pm || !pm.last4) {
    return null;
  }
  const brand = pm.brand
    ? pm.brand.charAt(0).toUpperCase() + pm.brand.slice(1)
    : "Payment method";
  const exp =
    pm.exp_month !== null && pm.exp_year !== null
      ? ` (exp ${String(pm.exp_month).padStart(2, "0")}/${pm.exp_year})`
      : "";
  return `${brand} ending in ${pm.last4}${exp}`;
});

function postAction(url: string, data: Record<string, string | number>): void {
  if (busy.value) return;
  busy.value = true;
  router.post(url, data, {
    preserveScroll: true,
    onFinish: () => {
      busy.value = false;
    },
  });
}

function openPortal(flow?: string): void {
  const payload: Record<string, string> = { return_path: routes.settingsBilling() };
  if (flow) {
    payload.flow = flow;
  }
  postAction(props.portal_url, payload);
}

function startCheckout(priceId: string): void {
  postAction(props.checkout_url, {
    price_id: priceId,
    return_path: routes.settingsBilling(),
  });
}

function submitSwap(): void {
  if (!props.active_swap_target_price_id) return;
  postAction(props.swap_url, {
    price_id: props.active_swap_target_price_id,
    proration_behavior: "create_prorations",
    return_path: routes.settingsBilling(),
  });
}

function submitQuantity(): void {
  const qty = Math.max(1, Math.min(1000, Math.trunc(seatQuantity.value || 1)));
  postAction(props.quantity_url, {
    quantity: qty,
    return_path: routes.settingsBilling(),
  });
}

function submitCancel(): void {
  postAction(props.cancel_url, { return_path: routes.settingsBilling() });
}

function submitResume(): void {
  postAction(props.resume_url, { return_path: routes.settingsBilling() });
}

function refreshStatus(): void {
  router.reload();
}
</script>

<template>
  <div data-page-component="Settings/Billing" :data-billing-state="stateKind">
    <header class="cm-topbar">
      <div class="cm-topbar-inner">
        <div class="cm-brand-group">
          <Link :href="routes.postsIndex()" class="cm-brand">Camavel Publishing</Link>
          <span class="cm-badge">Inertia v3 + SAQ A</span>
        </div>
        <nav class="cm-nav" aria-label="Workspace">
          <Link :href="routes.postsIndex()" class="cm-nav-link">Posts</Link>
          <Link :href="routes.settingsBilling()" class="cm-nav-link is-active">Billing</Link>
          <a :href="props.html_companion_url" class="cm-nav-link" data-testid="html-billing-link">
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
        <h1>Billing and Subscription</h1>

        <div
          v-if="
            props.billing_enabled &&
            (stateKind === 'active' || (stateKind === 'trialing' && props.subscription))
          "
          class="cm-actions"
        >
          <button
            type="button"
            class="cm-btn cm-btn-primary"
            :disabled="busy"
            data-testid="billing-portal-primary"
            @click="openPortal()"
          >
            Manage in Stripe Billing Portal
          </button>
        </div>

        <div v-if="props.billing_enabled && stateKind === 'grace'" class="cm-actions">
          <button
            type="button"
            class="cm-btn cm-btn-primary"
            :disabled="busy"
            data-testid="billing-resume-btn"
            @click="submitResume()"
          >
            Resume subscription
          </button>
          <button
            type="button"
            class="cm-btn cm-btn-secondary"
            :disabled="busy"
            data-testid="billing-portal-secondary"
            @click="openPortal()"
          >
            Billing Portal
          </button>
        </div>

        <div v-if="props.billing_enabled && stateKind === 'past_due'" class="cm-actions">
          <button
            type="button"
            class="cm-btn cm-btn-primary"
            :disabled="busy"
            data-testid="billing-update-pm-btn"
            @click="openPortal('payment_method_update')"
          >
            Update payment method in Stripe
          </button>
          <button
            type="button"
            class="cm-btn cm-btn-secondary"
            :disabled="busy"
            data-testid="billing-portal-cancel-exit"
            @click="openPortal()"
          >
            Cancel or manage
          </button>
        </div>
      </div>

      <div
        v-if="props.flash_notice"
        role="status"
        class="cm-flash cm-flash-success"
        data-testid="billing-flash-notice"
      >
        {{ props.flash_notice }}
      </div>

      <div
        v-if="props.flash_error"
        role="alert"
        class="cm-error-summary"
        data-testid="billing-flash-error"
      >
        {{ props.flash_error }}
      </div>

      <div
        v-if="stateKind === 'trialing'"
        role="status"
        class="cm-flash cm-flash-success"
        data-testid="billing-banner-trialing"
      >
        <template v-if="props.subscription">
          Free trial active through {{ props.subscription.trial_ends_at ?? "end of trial" }}. You
          can cancel in one click before renewal with zero charge.
        </template>
        <template v-else>
          Free workspace trial active through {{ props.generic_trial_ends_at ?? "end of trial" }}.
          No card is on file yet; choose a plan below before your trial ends to keep full access.
        </template>
      </div>

      <div
        v-if="stateKind === 'confirming' && props.confirming"
        role="status"
        class="cm-alert-warn"
        data-testid="billing-banner-confirming"
      >
        Confirming your checkout session ({{ props.confirming.stripe_session_id }}) with Stripe.
        Your workspace unlocks automatically as soon as settlement completes; please do not submit
        a second payment.
      </div>

      <div
        v-if="stateKind === 'past_due'"
        role="alert"
        class="cm-error-summary"
        data-testid="billing-banner-past-due"
      >
        <p class="cm-error-heading">
          Payment action required
          <span v-if="props.subscription?.latest_invoice_id">
            for invoice {{ props.subscription.latest_invoice_id }}
          </span>
        </p>
        <p>
          Your bank requested 3D Secure verification or an updated card. Complete payment on
          Stripe's hosted Billing Portal to avoid service interruption.
        </p>
      </div>

      <div
        v-if="stateKind === 'grace'"
        role="status"
        class="cm-alert-warn"
        data-testid="billing-banner-grace"
      >
        Cancellation scheduled. Your {{ props.subscription?.plan_label ?? "workspace" }}
        entitlement remains active until {{ props.subscription?.ends_at ?? "period end" }}, and you
        will not be billed again unless you resume.
      </div>

      <section
        v-if="
          props.subscription &&
          (stateKind === 'active' ||
            stateKind === 'trialing' ||
            stateKind === 'past_due' ||
            stateKind === 'grace')
        "
        class="cm-card"
        data-testid="billing-subscription-card"
      >
        <div class="cm-label-row">
          <strong>
            {{ props.subscription.plan_label }} ({{ props.subscription.quantity ?? 1 }}
            {{ (props.subscription.quantity ?? 1) === 1 ? "seat" : "seats" }})
          </strong>
          <span class="cm-badge" data-testid="billing-state-badge">{{ stateBadgeLabel }}</span>
        </div>

        <p v-if="stateKind === 'active'" class="cm-post-meta">
          {{ props.subscription.price_formatted }}
          <span v-if="props.subscription.current_period_end">
            | Next renewal on {{ props.subscription.current_period_end }}
          </span>
          <span v-if="paymentMethodLabel"> | Default payment: {{ paymentMethodLabel }}</span>
        </p>

        <p v-else-if="stateKind === 'trialing'" class="cm-post-meta">
          $0.00 due today | First {{ props.subscription.price_formatted }} charge on
          {{ props.subscription.trial_ends_at ?? "end of trial" }}
          <span v-if="paymentMethodLabel"> | Default payment: {{ paymentMethodLabel }}</span>
        </p>

        <p v-else-if="stateKind === 'past_due'" class="cm-post-meta">
          {{ props.subscription.price_formatted }} overdue | Automatic retry scheduled by Stripe
          <span v-if="paymentMethodLabel"> | {{ paymentMethodLabel }}</span>
        </p>

        <p v-else-if="stateKind === 'grace'" class="cm-post-meta">
          Access ends {{ props.subscription.ends_at ?? "period end" }} | Resuming restores
          recurring renewal without a new checkout
          <span v-if="paymentMethodLabel"> | {{ paymentMethodLabel }}</span>
        </p>

        <div
          v-if="
            props.billing_enabled &&
            (stateKind === 'active' || (stateKind === 'trialing' && props.subscription))
          "
          class="cm-actions"
        >
          <form class="cm-actions" data-testid="billing-quantity-form" @submit.prevent="submitQuantity">
            <label for="billing-seat-qty" class="cm-post-meta">Seats:</label>
            <input
              id="billing-seat-qty"
              v-model.number="seatQuantity"
              type="number"
              min="1"
              max="1000"
              class="cm-input"
              style="width: 84px"
            />
            <button
              type="submit"
              class="cm-btn cm-btn-secondary"
              :disabled="busy"
              data-testid="billing-quantity-submit"
            >
              Update seats
            </button>
          </form>

          <button
            v-if="props.active_swap_target_price_id && props.active_swap_target_label"
            type="button"
            class="cm-btn cm-btn-secondary"
            :disabled="busy"
            data-testid="billing-swap-btn"
            @click="submitSwap()"
          >
            {{ props.active_swap_target_label }}
          </button>

          <button
            type="button"
            class="cm-btn cm-btn-secondary"
            :disabled="busy"
            data-testid="billing-cancel-btn"
            @click="submitCancel()"
          >
            Cancel at period end
          </button>
        </div>
      </section>

      <section
        v-if="stateKind === 'confirming' && props.confirming"
        class="cm-card"
        data-testid="billing-confirming-card"
      >
        <div class="cm-label-row">
          <strong>Awaiting signed Stripe webhook settlement</strong>
          <span class="cm-badge" data-testid="billing-state-badge">Pending webhook</span>
        </div>
        <p class="cm-post-meta">
          Session {{ props.confirming.stripe_session_id }} | Expected:
          {{ props.confirming.expected_plan_label }}
          <span v-if="props.confirming.expected_amount_formatted">
            ({{ props.confirming.expected_amount_formatted }})
          </span>
          | Checked at {{ props.confirming.checked_at }}
        </p>
        <div class="cm-actions">
          <button
            type="button"
            class="cm-btn cm-btn-secondary"
            data-testid="billing-refresh-status"
            @click="refreshStatus()"
          >
            Refresh status
          </button>
        </div>
      </section>

      <section
        v-if="stateKind === 'empty' || (stateKind === 'trialing' && !props.subscription)"
        class="cm-card"
        data-testid="billing-empty-plans-card"
      >
        <div class="cm-label-row">
          <strong>Choose a workspace plan</strong>
          <span class="cm-badge" data-testid="billing-state-badge">Hosted Checkout</span>
        </div>
        <ul class="cm-post-list">
          <li v-for="plan in props.plans" :key="plan.price_id" class="cm-post-item">
            <div>
              <strong>{{ plan.name }}</strong>
              <div class="cm-post-meta">{{ plan.price_formatted }} | {{ plan.summary }}</div>
            </div>
            <button
              v-if="props.billing_enabled"
              type="button"
              :class="plan.is_primary ? 'cm-btn cm-btn-primary' : 'cm-btn cm-btn-secondary'"
              :disabled="busy"
              :data-testid="`billing-select-${plan.price_id}`"
              @click="startCheckout(plan.price_id)"
            >
              {{
                plan.trial_days !== null
                  ? `Start ${plan.trial_days}-day trial`
                  : `Select ${plan.name}`
              }}
            </button>
            <span v-else class="cm-post-meta">Configure Stripe keys to enable checkout</span>
          </li>
        </ul>
      </section>

      <section
        v-if="stateKind !== 'empty' && stateKind !== 'confirming'"
        class="cm-card"
        data-testid="billing-invoices-card"
      >
        <div class="cm-label-row">
          <strong>Invoices and one-time receipts</strong>
          <span class="cm-post-meta">Hosted PDFs served by Stripe</span>
        </div>
        <ul class="cm-post-list">
          <li v-if="props.invoices.length === 0" class="cm-post-item">
            <span class="cm-post-meta">No finalized invoices recorded yet.</span>
          </li>
          <li v-for="inv in props.invoices" :key="inv.stripe_invoice_id" class="cm-post-item">
            <div>
              <strong>{{ inv.number }} | {{ inv.description }}</strong>
              <div class="cm-post-meta">
                {{ inv.created_at }} | {{ inv.total_formatted }}
                <span v-if="inv.tax_formatted"> (incl. {{ inv.tax_formatted }} tax)</span> |
                {{ inv.status }}
              </div>
            </div>
            <div class="cm-actions">
              <span class="cm-badge">{{ inv.status }}</span>
              <a
                :href="`${routes.settingsBillingInvoiceHosted()}?invoice_id=${encodeURIComponent(inv.stripe_invoice_id)}`"
                class="cm-btn cm-btn-secondary"
                :data-testid="`billing-invoice-hosted-${inv.stripe_invoice_id}`"
              >
                Hosted invoice
              </a>
            </div>
          </li>
        </ul>
      </section>
    </main>
  </div>
</template>
