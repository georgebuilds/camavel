---
layout: home
title: Camavel
titleTemplate: false
search: false
markdownStyles: false
description: "An MIT-licensed, Laravel-inspired full-stack web framework for OCaml: direct-style Eio handlers, access-indexed GADT routes, dual-mode Melange and TypeScript contracts, cancellation-safe SQLite 3 and PostgreSQL 16 transactions, SQL-first migrations with drift checks, Inertia v3 + Vue 3 and zero-PPX Camavel_html views, and a port-holding camavel dev supervisor."
---

<script setup lang="ts">
import { withBase } from 'vitepress'

const link = (path: string) => withBase(path)
</script>

<main class="fw-home">
  <section class="fw-hero">
    <div class="fw-hero-copy">
      <p class="fw-stage">Pre-1.0 Beta</p>
      <div class="fw-hero-brand">
        <img
          class="fw-hero-logo"
          :src="link('/logo.svg')"
          alt="Camavel logo"
          width="95"
          height="108"
        />
        <h1>Cam<span>avel</span></h1>
      </div>
      <p class="fw-lede">An MIT-licensed, Laravel-inspired full-stack web framework for OCaml.</p>
      <p class="fw-intro">Direct-style Eio concurrency, access-indexed GADT routes, dual-mode <code>camavel.shared</code> contracts for Yojson, TypeScript, and Melange, cancellation-safe SQLite 3 and PostgreSQL 16 transactions, SQL-first migrations with drift checks, Inertia v3 + Vue 3 alongside zero-PPX <code>Camavel_html</code> + HTMX, and a hot-reloading <code>camavel dev</code> supervisor.</p>
      <div class="fw-actions">
        <a class="fw-button" :href="link('/v0.3/guide/getting-started.html')">Quickstart</a>
        <a class="fw-button fw-button-secondary" :href="link('/v0.3/tutorial/')">7-Chapter Tutorial</a>
        <a class="fw-button fw-button-secondary" :href="link('/v0.3/reference/from-laravel-to-ocaml.html')">Laravel to Camavel Glossary</a>
        <a class="fw-button fw-button-secondary" :href="link('/v0.3/reference/packages.html')">Package Map</a>
        <a class="fw-button fw-button-secondary" :href="link('/api/index.html')" target="_self">API Reference</a>
      </div>
    </div>
    <TinkerTerminal />
  </section>

  <section class="fw-section" aria-labelledby="workbench-heading">
    <div class="fw-section-head">
      <h2 id="workbench-heading">Four compiler-checked boundaries in one vertical slice</h2>
      <p>Follow one request from a dual-mode GADT route through a reified contract, a direct-style Eio transaction, and a type-checked Vue 3 form.</p>
    </div>
    <ol class="fw-trace-strip" aria-label="Follow one request">
      <li><span>Route</span><code>Route.Auth.Authenticated : ('params, _) Route.t</code><small>Access-indexed GADT routes shared between native OCaml and Melange</small></li>
      <li><span>Handler</span><code>Camavel.Env.t -&gt; Session.Principal.t -&gt; Request.t</code><small>Direct-style Eio handlers over explicit capability records without monad stacks</small></li>
      <li><span>Transaction</span><code>Camavel_db.Tx.transaction env.db</code><small>One checked-out SQL connection with protected rollback and atomic Jobs.enqueue</small></li>
      <li><span>Response</span><code>Inertia.render / Camavel_html</code><small>Single-source Contract.t driving Yojson, generated types.ts, Vue 3, and HTMX</small></li>
    </ol>
    <WorkbenchTabs />
  </section>

  <section class="fw-section" aria-labelledby="shipped">
    <div class="fw-section-head">
      <h2 id="shipped">What ships in the pre-1.0 alpha</h2>
      <p>Every subsystem below is built, tested, and wired into the reference publishing application on the pinned MIT-licensed OCaml 5 toolchain.</p>
    </div>
    <ul class="fw-features">
      <li class="fw-feature">
        <span class="fw-pill">Shipped</span>
        <h3>Zero-Docker SQLite &amp; PostgreSQL 16</h3>
        <p><code>camavel new</code> defaults to local SQLite 3 WAL mode with companion migrations and drift checks. Switch to PostgreSQL 16 with <code>--db postgres</code> or <code>.env</code> without editing application code.</p>
      </li>
      <li class="fw-feature">
        <span class="fw-pill">Shipped</span>
        <h3>GADT routes &amp; dual-mode contracts</h3>
        <p>Pure <code>Stdlib</code>-only <code>camavel_shared</code> compiles to both native OCaml and Melange, driving Yojson codecs, deterministic <code>camavel contract:generate</code> TypeScript files, 3-state <code>Patch.t</code>, and <code>camavel route:list</code>.</p>
      </li>
      <li class="fw-feature">
        <span class="fw-pill">Shipped</span>
        <h3>Cancellation-safe transactions &amp; db:check</h3>
        <p>Framework-owned <code>Camavel_db.Pool</code> and opaque single-connection <code>Camavel_db.Tx.t</code> prevent nested checkouts, poison mid-query cancelled sockets, batch-load relations with <code>Batch_loader</code>, and verify SQL via <code>camavel db:check</code>.</p>
      </li>
      <li class="fw-feature">
        <span class="fw-pill">Shipped</span>
        <h3>SQL-first migrations &amp; catalog drift</h3>
        <p>Plain reviewed SQL files with optional <code>.sqlite.sql</code> companions, SHA-256 history verification, PostgreSQL advisory locking, non-transactional index recovery, and <code>camavel migrate:check-drift</code>.</p>
      </li>
      <li class="fw-feature">
        <span class="fw-pill">Shipped</span>
        <h3>Inertia v3 + Vue 3 &amp; Camavel_html + HTMX</h3>
        <p>Full Inertia v3 wire protocol (<code>&lt;script data-page="app"&gt;</code>, <code>303</code> coercion, <code>409</code> asset reload, top-level <code>flash</code>, <code>$bigint</code>) alongside zero-PPX escaped <code>Camavel_html</code> and <code>Hx.*</code> HTMX views.</p>
      </li>
      <li class="fw-feature">
        <span class="fw-pill">Shipped</span>
        <h3>camavel CLI, live dev reload &amp; tinker</h3>
        <p>Port-holding <code>camavel dev</code> over Dune RPC v1 and direct <code>ocamlrun</code> bytecode workers with HTML/JSON <code>500</code> compile overlays, <code>camavel tinker</code> REPL, <code>make:*</code> generators, and <code>skills:check</code>.</p>
      </li>
    </ul>
    <p class="fw-note">This is a pre-1.0 alpha release. All core runtime, routing, contracts, SQLite 3 and PostgreSQL 16 data layers, migrations <code>0001..0007</code>, Argon2id accounts and database sessions, smart-type validation and 3-state <code>Patch.t</code>, pure <code>Camavel.Gate</code> policies and edge security, streaming uploads, typed mail with <code>/_dev/mail</code> capture, Inertia v3 + Vue 3, <code>Camavel_html</code> + HTMX, and the <code>camavel</code> CLI are live on <code>main</code>. Upcoming Production Operations and Public Beta milestones are tracked on the <a :href="link('/v0.3/reference/roadmap.html')">roadmap</a>.</p>
    <p class="fw-note"><a :href="link('/v0.3/guide/post-quantum-tls.html')">Post-quantum TLS</a>: put Camavel behind a proxy that supports X25519MLKEM768. Camavel's own TLS driver does not support it yet.</p>
  </section>

  <section class="fw-section" aria-labelledby="proof">
    <div class="fw-section-head">
      <h2 id="proof">Measured, not promised</h2>
      <p>Core reload, connection-pool cancellation, template compilation, and dependency-isolation boundaries were benchmarked on pinned toolchains. Full numbers live in the <a :href="link('/v0.3/reference/runtime-benchmarks.html')">runtime benchmarks reference</a>.</p>
    </div>
    <ul class="fw-metrics">
      <li class="fw-metric"><strong>~610 ms</strong><span>Median warm edit-to-200 reload across controller, view, and model changes</span></li>
      <li class="fw-metric"><strong>80.9 ms</strong><span>Median warm <code>Camavel_html</code> view compile time with zero PPX overhead</span></li>
      <li class="fw-metric"><strong>0 leaks</strong><span>Pool cancellation leaks across 3 consecutive 1,000-cancellation PostgreSQL runs</span></li>
      <li class="fw-metric"><strong>0 Cloud SDKs</strong><span>In the default MIT lockfile; production drivers stay isolated in their own Dune workspaces</span></li>
    </ul>
  </section>

  <section class="fw-explore" aria-labelledby="explore">
    <h2 id="explore">Explore the documentation</h2>
    <div class="fw-explore-links">
      <article>
        <h3><a :href="link('/v0.3/tutorial/')">Team Publishing Tutorial</a></h3>
        <p>Follow the seven-chapter architecture from initial SQLite and PostgreSQL setup to full verification.</p>
        <ul>
          <li><a :href="link('/v0.3/guide/getting-started.html')">Zero-Docker quickstart</a></li>
          <li><a :href="link('/v0.3/tutorial/01-setup-and-migrations.html')">Ch. 1: Setup and migrations</a></li>
          <li><a :href="link('/v0.3/tutorial/02-accounts-and-auth.html')">Ch. 2: Accounts and session auth</a></li>
          <li><a :href="link('/v0.3/tutorial/05-uploads-and-storage.html')">Ch. 5: File uploads and storage</a></li>
          <li><a :href="link('/v0.3/tutorial/06-typed-mail-and-capture.html')">Ch. 6: Typed mail and capture</a></li>
          <li><a :href="link('/v0.3/tutorial/07-testing-and-verification.html')">Ch. 7: Testing and verification</a></li>
        </ul>
      </article>
      <article>
        <h3><a :href="link('/v0.3/concepts/')">Core Concepts</a></h3>
        <p>Understand the direct-style OCaml 5 and Eio invariants checked at compile time.</p>
        <ul>
          <li><a :href="link('/v0.3/concepts/eio-env-and-tx.html')">Direct-style Eio, Env.t, and Tx.t</a></li>
          <li><a :href="link('/v0.3/concepts/routing-and-contracts.html')">Routing and dual-mode contracts</a></li>
          <li><a :href="link('/v0.3/concepts/models-and-queries.html')">Models, queries, and db:check</a></li>
          <li><a :href="link('/v0.3/concepts/frontend-paths.html')">Inertia v3 and Camavel_html parity</a></li>
          <li><a :href="link('/v0.3/concepts/ecosystem.html')">Camavel ecosystem: core, add-ons, drivers, and companions</a></li>
          <li><a :href="link('/v0.3/concepts/packages-and-drivers.html')">Package isolation and licensing</a></li>
        </ul>
      </article>
      <article>
        <h3><a :href="link('/v0.3/guide/database-backends.html')">Guides &amp; Cookbook</a></h3>
        <p>Subsystem documentation and practical recipes grounded in the shipping starter app.</p>
        <ul>
          <li><a :href="link('/v0.3/guide/database-backends.html')">SQLite &amp; PostgreSQL backends</a></li>
          <li><a :href="link('/v0.3/guide/migrations.html')">Migrations and schema drift</a></li>
          <li><a :href="link('/v0.3/guide/frontend-and-views.html')">Frontend, Inertia, and views</a></li>
          <li><a :href="link('/v0.3/guide/cli-and-dev-workflow.html')">CLI and dev workflow</a></li>
          <li><a :href="link('/v0.3/cookbook/typed-endpoint.html')">Recipe: Add a typed API endpoint</a></li>
          <li><a :href="link('/v0.3/cookbook/n-plus-one-free-queries.html')">Recipe: N+1-free list queries</a></li>
        </ul>
      </article>
      <article>
        <h3><a :href="link('/v0.3/reference/from-laravel-to-ocaml.html')">Reference &amp; Glossary</a></h3>
        <p>Translate Laravel primitives, inspect workspace packages, CLI flags, and status codes.</p>
        <ul>
          <li><a :href="link('/v0.3/reference/from-laravel-to-ocaml.html')">Laravel to Camavel glossary</a></li>
          <li><a :href="link('/v0.3/reference/packages.html')">Package map</a></li>
          <li><a :href="link('/api/index.html')" target="_self">Unified API reference (odoc)</a></li>
          <li><a :href="link('/v0.3/reference/cli.html')">camavel CLI reference</a></li>
          <li><a :href="link('/v0.3/reference/configuration.html')">Environment variables</a></li>
          <li><a :href="link('/v0.3/reference/roadmap.html')">Roadmap and status</a></li>
        </ul>
      </article>
    </div>
  </section>
</main>
