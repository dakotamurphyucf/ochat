type phase =
  | Pending
  | Admitted
  | Retired

type t = { mutable phase : phase }

let create () = { phase = Pending }

let admit t =
  match t.phase with
  | Pending ->
    t.phase <- Admitted;
    true
  | Admitted | Retired -> false
;;

let is_admitted t =
  match t.phase with
  | Admitted -> true
  | Pending | Retired -> false
;;

type retirement =
  | Cancel_pending
  | Await_readback

let retire t =
  match t.phase with
  | Admitted -> Await_readback
  | Pending | Retired ->
    t.phase <- Retired;
    Cancel_pending
;;
