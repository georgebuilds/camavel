type entry = {
  name : string;
  sql : string;
  param_count : int;
  result_columns : int;
}

val register : entry -> unit
val all : unit -> entry list
