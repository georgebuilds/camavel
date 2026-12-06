type entry = {
  name : string;
  sql : string;
  param_count : int;
  result_columns : int;
}

let entries : entry list ref = ref []
let register entry = entries := !entries @ [ entry ]
let all () = !entries
