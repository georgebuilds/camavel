type t = { namespace : string; directory : string }

let make ?(namespace = "default") ~directory () = { namespace; directory }
