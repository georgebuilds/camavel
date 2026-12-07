(** Embedded TypeScript React starter template file bundle compiled into
    [camavel new --react]. *)

(** {1 Types and operations} *)

type file_entry = { rel_path : string; contents : string }

val files : file_entry list
