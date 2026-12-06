(** Embedded Melange + reason-react starter template file bundle compiled into
    [camavel new --melange]. *)

(** {1 Types and operations} *)

type file_entry = { rel_path : string; contents : string }

val files : file_entry list
