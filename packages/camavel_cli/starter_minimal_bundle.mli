(** Embedded opt-in minimal starter overlay compiled into
    [camavel new --minimal]. *)

type file_entry = {
  rel_path : string;  (** Profile-prefixed path within [starter-minimal/] *)
  contents : string;
}

val files : file_entry list
(** Deterministically sorted overlay files. [common/] entries apply to every
    frontend profile; [vue/], [react/], and [melange/] entries apply to the
    selected profile only. *)
