# Sanctum-style personal access tokens: plan report

Status: planning only. No application code, migration, dependency, or route changed.

## What is here

| File | Purpose |
|---|---|
| `page.src.html` | The plan. Edit this, then rebuild. |
| `samples/tokens.html` | Four GUI samples (token list, narrow list, create form, device approval) in the starter's own classes. |
| `planning-doc.json` | Build config. Points at `starter/resources/css/app.css` and is plain CSS (no Tailwind). |
| `page.html` | The built, self-contained page. Open it in a browser. It loads fonts and the diagram library from public CDNs. |
| `REPORT.md` | This file. |

`page.artifact.html` and `build/` are generated and are not committed.

## Rebuild

From the repository root, with the planning-docs skill installed:

```bash
python3 <skill>/scripts/build.py all .notes/sanctum-tokens
python3 <skill>/scripts/lint_artifact.py .notes/sanctum-tokens/page.artifact.html
```

`.notes/` is gitignored in this repository. The plan files were added with `git add -f` because the task asked for the plan to be committed.

## The plan in brief

- **Recommendation:** a new official add-on package, `camavel_sanctum`, in `packages/`, released with Camavel and depending on `camavel (= :version)`. Core, a driver overlay, a `lantern-*` package, and a separate repository are weighed in section 5.
- **Design:** `Session.Principal.t` does not change. A bearer token authenticates through the router's existing `load_principal` seam, and abilities travel in a typed request attribute. A route can enter a token scope only after it declares an ability, so a forgotten ability is a compile error.
- **Storage:** SHA-256 of a 256-bit secret, found by a public lookup id, compared with `Eqaf.equal`. Revocation keeps the row. Two tables first, a third with device approval, each as a PostgreSQL and SQLite pair.
- **Order:** fourteen pull requests in five phases. The first usable result (an operator-minted token that calls `/api/posts`) arrives with pull request 6.
- **Open decisions:** Q1 to Q10 in section 13. Q1 to Q5 change what gets built.

## What was verified

- The facts in section 3 and the wiring in section 6.3 were read from `main` at `c488973`, including `router.mli`, `request.mli`, `rate_limit.mli`, `session.mli`, `csrf.mli`, the starter's `application.ml`, and the starter migrations.
- The wallet facts were read from `lantern-wei` `origin/main` and its published plan.
- The Laravel Sanctum rows in section 4 for token format, hashing, lookup, abilities, expiry, last use, bearer parsing, guard order, ability middleware, single-page mode, and pruning were read from the 4.x documentation on 2026-12-09.
- The page lints clean. Contrast was computed for the new primitives (text pairs 6.7:1 to 17.5:1).
- In a browser: all six diagrams render without syntax errors and the console is empty. There is no sideways scroll at 1280 px or 390 px. All twelve sample states were switched through and each shows one heading and the expected variants. Seven states were also checked by eye (list, just created, at the limit, email not verified, create form with errors, create form everything ticked, device approval review), some in the light theme and some in the dark theme.

## What was not

- Nothing was compiled or run. Every OCaml signature in the plan is intent, and each pull request confirms what it uses.
- Two facts are assumed and are settled first in pull request 5: that `Session.Principal.t` can be built by another package, and that the session middleware does not refresh a cookie presented with a bearer request (section 12).
- The cited RFCs (6750, 8628, 9110, 9562) were not re-fetched. The Sanctum rows on revocation, management, rate limits, audit, and the test helper describe documented usage and were not re-read.
- The state of Camavel's opam submission is as of 2026-12-09.
- Not checked by eye: the empty list, the empty create form, and the device enter, approved, and expired states.
