type t = string
[@@deriving eq, ord, show]

let fresh =
let current_id = ref 0
in fun () -> let id = "t_" ^ string_of_int !current_id in
incr current_id; id