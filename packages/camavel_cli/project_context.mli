(** Workspace layout and frontend profile detection distinguishing the monorepo
    starter from standalone scaffolded applications. *)

(** {1 Types and operations} *)

type layout = Monorepo_starter | Standalone_app
type frontend = Vue_ts | Melange_react | React_ts

val frontend_to_string : frontend -> string

type t = {
  layout : layout;
  frontend : frontend;
  dune_root : string;  (** Directory containing root dune-project *)
  app_root : string;
      (** [<dune_root>/starter], [<dune_root>/starter-melange], or
          [<dune_root>/starter-react] in monorepo; [<dune_root>] in standalone
      *)
  package_slug : string;
      (** ["camavel"] in monorepo; e.g. ["acme-blog"] in standalone *)
  shared_lib : string;  (** ["starter_shared"] or ["<snake>_shared"] *)
  shared_module : string;  (** ["Starter_shared"] or ["<Pascal>_shared"] *)
  app_lib : string;  (** ["starter_app"] or ["<snake>_app"] *)
  app_module : string;  (** ["Starter_app"] or ["<Pascal>_app"] *)
  worker_target : string;  (** ["starter/bin/main.bc"] or ["bin/main.bc"] *)
  melange_watch_target : string option;
      (** [Some "@frontend/melange"] or
          [Some "@starter-melange/frontend/melange"] in Melange projects; [None]
          in Vue 3 projects *)
  utop_target : string;  (** ["starter/app"] or ["app"] *)
  migrations_dir : string;  (** [<app_root>/database/migrations] *)
  skills_dir : string;  (** [<app_root>/.agents/skills] *)
}

val detect : ?start_dir:string -> unit -> (t, string) result

val read_dotenv_var : ?start_dir:string -> key:string -> unit -> string option
(** Reads a non-empty trimmed variable from the detected project's [.env] file
    (searching [<app_root>/.env], [<dune_root>/.env], and ["./.env"]). *)
