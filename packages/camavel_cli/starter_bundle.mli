(** Embedded Vue 3 + Inertia v3 starter template file bundle compiled into
    [camavel new]. *)

(** {1 Types and operations} *)

type file_entry = {
  rel_path : string;  (** Slash-normalized path relative to starter/ root *)
  contents : string;
}

val files : file_entry list
(** Deterministic lexicographically sorted manifest generated at build time from
    tracked files under [starter/] plus root [.ocamlformat] and [LICENSE]. *)
