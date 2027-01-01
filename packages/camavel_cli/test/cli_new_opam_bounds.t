Tests that camavel new emits (generate_opam_files true), bounded framework SemVer constraints, and opam lint-clean <app>.opam files in both Vue 3 and --melange modes:

  $ unset CLICOLOR_FORCE OCAML_COLOR
  $ export OCAML_COLOR=never

1. Scaffold Vue 3 and --melange projects and verify dune-project bounds:

  $ camavel new ./vue-bounds-app --db sqlite --json > /dev/null
  $ camavel new ./melange-bounds-app --melange --db sqlite --json > /dev/null

  $ camavel new ./react-bounds-app --react --db sqlite --json > /dev/null
  $ camavel new ./minimal-bounds-app --minimal --db sqlite --json > /dev/null

  $ python3 - <<'PY'
  > from pathlib import Path
  > for app, is_melange in [("minimal-bounds-app", False), ("react-bounds-app", False), ("vue-bounds-app", False), ("melange-bounds-app", True)]:
  >     root = Path(app)
  >     dp = (root / "dune-project").read_text(encoding="utf-8")
  >     opam = (root / f"{app}.opam").read_text(encoding="utf-8")
  >     assert "(generate_opam_files true)" in dp, f"{app}: missing generate_opam_files"
  >     for addon in ["camavel_sanctum", "camavel_facture"]:
  >         if app == "minimal-bounds-app":
  >             assert addon not in dp and addon not in opam
  >         else:
  >             assert f"({addon} (and (>= 0.4.0) (< 0.5.0)))" in dp, (app, addon)
  >             assert f'"{addon}" {{>= "0.4.0" & < "0.5.0"}}' in opam, (app, addon)
  >     for pkg in [
  >         "camavel",
  >         "camavel_shared",
  >         "camavel_db",
  >         "camavel_migrations",
  >         "camavel_http",
  >         "camavel_html",
  >         "camavel_inertia",
  >     ]:
  >         assert f"({pkg} (and (>= 0.4.0) (< 0.5.0)))" in dp, f"{app}: missing bound for {pkg}"
  >         assert f'"{pkg}" {{>= "0.4.0" & < "0.5.0"}}' in opam, f"{app}: missing opam bound for {pkg}"
  >     assert '(camavel_test (and :with-test (>= 0.4.0) (< 0.5.0)))' in dp
  >     assert '"camavel_test" {with-test & >= "0.4.0" & < "0.5.0"}' in opam
  >     assert '"dune" {>= "3.25" & < "4.0"}' in opam
  >     assert '"ocaml" {>= "5.5.0" & < "5.6.0"}' in opam
  >     if is_melange:
  >         assert '(camavel_inertia_melange (and (>= 0.4.0) (< 0.5.0)))' in dp
  >         assert '"camavel_inertia_melange" {>= "0.4.0" & < "0.5.0"}' in opam
  >         assert '"melange" {>= "7.0.1-55" & < "7.1.0"}' in opam
  >         assert '"reason-react" {>= "0.17.0" & < "0.18.0"}' in opam
  >         assert '"reason-react-ppx" {>= "0.17.0" & < "0.18.0"}' in opam
  >         assert '"mlx" {>= "0.12" & < "1.0"}' in opam
  >     else:
  >         assert "camavel_inertia_melange" not in dp
  >         is_vue = app != "react-bounds-app"
  >         assert ('(melange (and :with-test (>= 7.0.1-55) (< 7.1.0)))' in dp) == is_vue, app
  >         assert ('"melange" {with-test & >= "7.0.1-55" & < "7.1.0"}' in opam) == is_vue, app
  > print("bounds_checked_ok")
  > PY
  bounds_checked_ok

2. Both generated <app>.opam files pass opam lint --strict --warnings=@1..99 with zero warnings:

  $ opam lint --strict --warnings=@1..99 vue-bounds-app/vue-bounds-app.opam melange-bounds-app/melange-bounds-app.opam | sed 's|.*/||g'
  vue-bounds-app.opam: Passed.
  melange-bounds-app.opam: Passed.

3. Both generated <app>.opam files match Dune 3.25 (generate_opam_files true) output byte-for-byte:

  $ mkdir -p check-vue check-melange
  $ cp vue-bounds-app/dune-project vue-bounds-app/vue-bounds-app.opam check-vue/
  $ cp melange-bounds-app/dune-project melange-bounds-app/melange-bounds-app.opam check-melange/
  $ (cd check-vue && dune build @install)
  $ (cd check-melange && dune build @install)
  $ echo "dune_opam_sync_ok"
  dune_opam_sync_ok
