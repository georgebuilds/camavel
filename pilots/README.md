# External Pilot Applications

This directory holds standalone domain overlays used to verify Camavel outside `starter/` and `starter-melange/`. Each pilot is scaffolded fresh into an isolated temporary workspace via `camavel new <workdir>/<name> [--melange] --db sqlite --framework-path <repo> --json` and overlaid with domain migrations, shared contracts, controllers, policies, mailables, frontend pages, and dual-dialect feature tests.

## Pilots

- `helpdesk-vue/`: Multi-team support ticket triage queue built on the Vue 3 + TypeScript starter (`0009_create_helpdesk_tickets.{sql,sqlite.sql}`, `Helpdesk_shared.Tickets_contract`, 3-state `Patch.t` triage, `Ticket_policy`, `5 MiB` streaming attachment uploads, transactional `Ticket_assigned_mail`, N+1 query bounds, and opt-in `Drill_probes`).
- `changelog-melange/`: Product release-notes publisher built on the Melange + `reason-react` starter (`0009_create_changelog_releases.{sql,sqlite.sql}`, direct `Changelog_shared.Releases_contract` import via `Contract_melange` without TypeScript codegen, 64-bit `view_count` precision, 3-state `Patch.t` clearing of `breaking_notes`, optimistic `version` conflict recovery, and transactional `Release_published_mail`).

## Running Verification

```bash
python3 scripts/run-pilot-suite.py --mode selftest --json
python3 scripts/run-pilot-suite.py --mode pilots --postgres-url "$DATABASE_URL" --json
env -u DOCKER_HOST python3 scripts/run-pilot-suite.py --mode onboarding --onboarding-max-seconds 600 --json
python3 scripts/run-pilot-suite.py --mode prod-drill --diagnosis-max-seconds 120 --json
python3 scripts/run-pilot-suite.py --mode all --postgres-url "$DATABASE_URL" --json
```

The pilot applications use separate temporary workspaces.
