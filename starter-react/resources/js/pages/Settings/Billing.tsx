import { useEffect, useState, type FormEvent } from "react";
import { Head, Link, router } from "@inertiajs/react";
import type { BillingSettingsProps } from "../../generated/types.ts";
import { routes } from "../../generated/routes.ts";
import { LayoutShell } from "../../components/LayoutShell.tsx";

function stateBadgeLabel(kind: BillingSettingsProps["state"]["kind"]): string {
  switch (kind) {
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
}

export default function SettingsBilling(props: BillingSettingsProps) {
  const [seatQuantity, setSeatQuantity] = useState<number>(props.subscription?.quantity ?? 1);
  const [busy, setBusy] = useState(false);

  useEffect(() => {
    if (typeof props.subscription?.quantity === "number" && props.subscription.quantity >= 1) {
      setSeatQuantity(props.subscription.quantity);
    }
  }, [props.subscription?.quantity]);

  const stateKind = props.state.kind;
  const pm = props.payment_method;
  const paymentMethodLabel =
    pm && pm.last4
      ? `${pm.brand ? pm.brand.charAt(0).toUpperCase() + pm.brand.slice(1) : "Payment method"} ending in ${pm.last4}${
          pm.exp_month !== null && pm.exp_year !== null
            ? ` (exp ${String(pm.exp_month).padStart(2, "0")}/${pm.exp_year})`
            : ""
        }`
      : null;

  function postAction(url: string, data: Record<string, string | number>): void {
    if (busy) return;
    setBusy(true);
    router.post(url, data, {
      preserveScroll: true,
      onFinish: () => setBusy(false),
    });
  }

  function openPortal(flow?: string): void {
    const payload: Record<string, string> = { return_path: routes.settingsBilling() };
    if (flow) payload.flow = flow;
    postAction(props.portal_url, payload);
  }

  function handleQuantitySubmit(e: FormEvent): void {
    e.preventDefault();
    const qty = Math.max(1, Math.min(1000, Math.trunc(seatQuantity || 1)));
    postAction(props.quantity_url, {
      quantity: qty,
      return_path: routes.settingsBilling(),
    });
  }

  return (
    <div data-page-component="Settings/Billing" data-billing-state={stateKind}>
      <Head title="Billing and Subscription" />
      <LayoutShell
        badge="Inertia v3 + SAQ A"
        navLinks={
          <nav className="cm-nav" aria-label="Workspace">
            <Link href={routes.postsIndex()} className="cm-nav-link">
              Posts
            </Link>
            <Link href={routes.settingsBilling()} className="cm-nav-link is-active">
              Billing
            </Link>
            <a
              href={props.html_companion_url}
              className="cm-nav-link"
              data-testid="html-billing-link"
            >
              HTMX Companion
            </a>
          </nav>
        }
      >
        <div className="cm-header-row">
          <h1>Billing and Subscription</h1>

          {props.billing_enabled &&
            (stateKind === "active" || (stateKind === "trialing" && props.subscription)) && (
            <div className="cm-actions">
              <button
                type="button"
                className="cm-btn cm-btn-primary"
                disabled={busy}
                data-testid="billing-portal-primary"
                onClick={() => openPortal()}
              >
                Manage in Stripe Billing Portal
              </button>
            </div>
          )}

          {props.billing_enabled && stateKind === "grace" && (
            <div className="cm-actions">
              <button
                type="button"
                className="cm-btn cm-btn-primary"
                disabled={busy}
                data-testid="billing-resume-btn"
                onClick={() =>
                  postAction(props.resume_url, { return_path: routes.settingsBilling() })
                }
              >
                Resume subscription
              </button>
              <button
                type="button"
                className="cm-btn cm-btn-secondary"
                disabled={busy}
                data-testid="billing-portal-secondary"
                onClick={() => openPortal()}
              >
                Billing Portal
              </button>
            </div>
          )}

          {props.billing_enabled && stateKind === "past_due" && (
            <div className="cm-actions">
              <button
                type="button"
                className="cm-btn cm-btn-primary"
                disabled={busy}
                data-testid="billing-update-pm-btn"
                onClick={() => openPortal("payment_method_update")}
              >
                Update payment method in Stripe
              </button>
              <button
                type="button"
                className="cm-btn cm-btn-secondary"
                disabled={busy}
                data-testid="billing-portal-cancel-exit"
                onClick={() => openPortal()}
              >
                Cancel or manage
              </button>
            </div>
          )}
        </div>

        {props.flash_notice && (
          <div role="status" className="cm-flash cm-flash-success" data-testid="billing-flash-notice">
            {props.flash_notice}
          </div>
        )}

        {props.flash_error && (
          <div role="alert" className="cm-error-summary" data-testid="billing-flash-error">
            {props.flash_error}
          </div>
        )}

        {stateKind === "trialing" && (
          <div role="status" className="cm-flash cm-flash-success" data-testid="billing-banner-trialing">
            {props.subscription
              ? `Free trial active through ${props.subscription.trial_ends_at ?? "end of trial"}. You can cancel in one click before renewal with zero charge.`
              : `Free workspace trial active through ${props.generic_trial_ends_at ?? "end of trial"}. No card is on file yet; choose a plan below before your trial ends to keep full access.`}
          </div>
        )}

        {stateKind === "confirming" && props.confirming && (
          <div role="status" className="cm-alert-warn" data-testid="billing-banner-confirming">
            Confirming your checkout session ({props.confirming.stripe_session_id}) with Stripe.
            Your workspace unlocks automatically as soon as settlement completes; please do not
            submit a second payment.
          </div>
        )}

        {stateKind === "past_due" && (
          <div role="alert" className="cm-error-summary" data-testid="billing-banner-past-due">
            <p className="cm-error-heading">
              Payment action required
              {props.subscription?.latest_invoice_id
                ? ` for invoice ${props.subscription.latest_invoice_id}`
                : ""}
            </p>
            <p>
              Your bank requested 3D Secure verification or an updated card. Complete payment on
              Stripe's hosted Billing Portal to avoid service interruption.
            </p>
          </div>
        )}

        {stateKind === "grace" && (
          <div role="status" className="cm-alert-warn" data-testid="billing-banner-grace">
            Cancellation scheduled. Your {props.subscription?.plan_label ?? "workspace"} entitlement
            remains active until {props.subscription?.ends_at ?? "period end"}, and you will not be
            billed again unless you resume.
          </div>
        )}

        {props.subscription &&
          (stateKind === "active" ||
            stateKind === "trialing" ||
            stateKind === "past_due" ||
            stateKind === "grace") && (
            <section className="cm-card" data-testid="billing-subscription-card">
              <div className="cm-label-row">
                <strong>
                  {props.subscription.plan_label} ({props.subscription.quantity ?? 1}{" "}
                  {(props.subscription.quantity ?? 1) === 1 ? "seat" : "seats"})
                </strong>
                <span className="cm-badge" data-testid="billing-state-badge">
                  {stateBadgeLabel(stateKind)}
                </span>
              </div>

              {stateKind === "active" && (
                <p className="cm-post-meta">
                  {props.subscription.price_formatted}
                  {props.subscription.current_period_end
                    ? ` | Next renewal on ${props.subscription.current_period_end}`
                    : ""}
                  {paymentMethodLabel ? ` | Default payment: ${paymentMethodLabel}` : ""}
                </p>
              )}

              {stateKind === "trialing" && (
                <p className="cm-post-meta">
                  $0.00 due today | First {props.subscription.price_formatted} charge on{" "}
                  {props.subscription.trial_ends_at ?? "end of trial"}
                  {paymentMethodLabel ? ` | Default payment: ${paymentMethodLabel}` : ""}
                </p>
              )}

              {stateKind === "past_due" && (
                <p className="cm-post-meta">
                  {props.subscription.price_formatted} overdue | Automatic retry scheduled by Stripe
                  {paymentMethodLabel ? ` | ${paymentMethodLabel}` : ""}
                </p>
              )}

              {stateKind === "grace" && (
                <p className="cm-post-meta">
                  Access ends {props.subscription.ends_at ?? "period end"} | Resuming restores
                  recurring renewal without a new checkout
                  {paymentMethodLabel ? ` | ${paymentMethodLabel}` : ""}
                </p>
              )}

              {props.billing_enabled &&
            (stateKind === "active" || (stateKind === "trialing" && props.subscription)) && (
                <div className="cm-actions">
                  <form
                    className="cm-actions"
                    data-testid="billing-quantity-form"
                    onSubmit={handleQuantitySubmit}
                  >
                    <label htmlFor="billing-seat-qty" className="cm-post-meta">
                      Seats:
                    </label>
                    <input
                      id="billing-seat-qty"
                      type="number"
                      min={1}
                      max={1000}
                      value={seatQuantity}
                      onChange={(e) => setSeatQuantity(Number(e.target.value))}
                      className="cm-input"
                      style={{ width: "84px" }}
                    />
                    <button
                      type="submit"
                      className="cm-btn cm-btn-secondary"
                      disabled={busy}
                      data-testid="billing-quantity-submit"
                    >
                      Update seats
                    </button>
                  </form>

                  {props.active_swap_target_price_id && props.active_swap_target_label && (
                    <button
                      type="button"
                      className="cm-btn cm-btn-secondary"
                      disabled={busy}
                      data-testid="billing-swap-btn"
                      onClick={() =>
                        postAction(props.swap_url, {
                          price_id: props.active_swap_target_price_id!,
                          proration_behavior: "create_prorations",
                          return_path: routes.settingsBilling(),
                        })
                      }
                    >
                      {props.active_swap_target_label}
                    </button>
                  )}

                  <button
                    type="button"
                    className="cm-btn cm-btn-secondary"
                    disabled={busy}
                    data-testid="billing-cancel-btn"
                    onClick={() =>
                      postAction(props.cancel_url, { return_path: routes.settingsBilling() })
                    }
                  >
                    Cancel at period end
                  </button>
                </div>
              )}
            </section>
          )}

        {stateKind === "confirming" && props.confirming && (
          <section className="cm-card" data-testid="billing-confirming-card">
            <div className="cm-label-row">
              <strong>Awaiting signed Stripe webhook settlement</strong>
              <span className="cm-badge" data-testid="billing-state-badge">
                Pending webhook
              </span>
            </div>
            <p className="cm-post-meta">
              Session {props.confirming.stripe_session_id} | Expected:{" "}
              {props.confirming.expected_plan_label}
              {props.confirming.expected_amount_formatted
                ? ` (${props.confirming.expected_amount_formatted})`
                : ""}{" "}
              | Checked at {props.confirming.checked_at}
            </p>
            <div className="cm-actions">
              <button
                type="button"
                className="cm-btn cm-btn-secondary"
                data-testid="billing-refresh-status"
                onClick={() => router.reload()}
              >
                Refresh status
              </button>
            </div>
          </section>
        )}

        {(stateKind === "empty" || (stateKind === "trialing" && !props.subscription)) && (
          <section className="cm-card" data-testid="billing-empty-plans-card">
            <div className="cm-label-row">
              <strong>Choose a workspace plan</strong>
              <span className="cm-badge" data-testid="billing-state-badge">
                Hosted Checkout
              </span>
            </div>
            <ul className="cm-post-list">
              {props.plans.map((plan) => (
                <li key={plan.price_id} className="cm-post-item">
                  <div>
                    <strong>{plan.name}</strong>
                    <div className="cm-post-meta">
                      {plan.price_formatted} | {plan.summary}
                    </div>
                  </div>
                  {props.billing_enabled ? (
                    <button
                      type="button"
                      className={
                        plan.is_primary ? "cm-btn cm-btn-primary" : "cm-btn cm-btn-secondary"
                      }
                      disabled={busy}
                      data-testid={`billing-select-${plan.price_id}`}
                      onClick={() =>
                        postAction(props.checkout_url, {
                          price_id: plan.price_id,
                          return_path: routes.settingsBilling(),
                        })
                      }
                    >
                      {plan.trial_days !== null
                        ? `Start ${plan.trial_days}-day trial`
                        : `Select ${plan.name}`}
                    </button>
                  ) : (
                    <span className="cm-post-meta">Configure Stripe keys to enable checkout</span>
                  )}
                </li>
              ))}
            </ul>
          </section>
        )}

        {stateKind !== "empty" && stateKind !== "confirming" && (
          <section className="cm-card" data-testid="billing-invoices-card">
            <div className="cm-label-row">
              <strong>Invoices and one-time receipts</strong>
              <span className="cm-post-meta">Hosted PDFs served by Stripe</span>
            </div>
            <ul className="cm-post-list">
              {props.invoices.length === 0 ? (
                <li className="cm-post-item">
                  <span className="cm-post-meta">No finalized invoices recorded yet.</span>
                </li>
              ) : (
                props.invoices.map((inv) => (
                  <li key={inv.stripe_invoice_id} className="cm-post-item">
                    <div>
                      <strong>
                        {inv.number} | {inv.description}
                      </strong>
                      <div className="cm-post-meta">
                        {inv.created_at} | {inv.total_formatted}
                        {inv.tax_formatted ? ` (incl. ${inv.tax_formatted} tax)` : ""} |{" "}
                        {inv.status}
                      </div>
                    </div>
                    <div className="cm-actions">
                      <span className="cm-badge">{inv.status}</span>
                      <a
                        href={`${routes.settingsBillingInvoiceHosted()}?invoice_id=${encodeURIComponent(inv.stripe_invoice_id)}`}
                        className="cm-btn cm-btn-secondary"
                        data-testid={`billing-invoice-hosted-${inv.stripe_invoice_id}`}
                      >
                        Hosted invoice
                      </a>
                    </div>
                  </li>
                ))
              )}
            </ul>
          </section>
        )}
      </LayoutShell>
    </div>
  );
}
