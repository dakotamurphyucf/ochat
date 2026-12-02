(** Opt-in history budget on a subscribed attachment. Bytes count each compact
    JSON public entry plus one array separator. The host can lower the budget
    to leave room for the enclosing frame. *)
val feature : string

type t = private
  { max_entries : int
  ; max_bytes : int
  }
[@@deriving equal, sexp]

val create : max_entries:int -> max_bytes:int -> (t, Error.t) result
val to_json : t -> Jsonaf.t
val of_json : Jsonaf.t -> (t, Error.t) result
