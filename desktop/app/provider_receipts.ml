open! Core
module P = Agent_protocol
module Connection = Agent_client.Connection
module Authority = Desktop_hosts.Profile.Authority

type owner = unit ref

let owner () = ref ()
let same_owner = phys_equal

type operation =
  | Login of owner * P.Provider_operator.Login_mode.t
  | Cancel
  | Logout
  | Select

type entry =
  { authority : Authority.t
  ; operation : operation
  ; mutable state : [ `Sending | `Awaiting of Connection.pending_command ]
  }

type t = { mutable entries : entry list }

let create () = { entries = [] }

let find t endpoint =
  List.find t.entries ~f:(fun entry ->
    Authority.equal entry.authority (Provider_endpoint.authority endpoint))
;;

let occupied t endpoint = Option.is_some (find t endpoint)

let remove t entry =
  t.entries <- List.filter t.entries ~f:(fun item -> not (phys_equal item entry))
;;

let unresolved () =
  P.Error.create
    Interrupted
    ~message:"Read the original provider operation’s result first."
    ~retryable:false
    ()
;;

let submit t endpoint connection operation ~f =
  if occupied t endpoint
  then Error (unresolved ())
  else if List.length t.entries >= 32
  then
    Error
      (P.Error.create
         Resource_limit
         ~message:"Too many provider operations are awaiting their original results."
         ~retryable:false
         ())
  else (
    let entry =
      { authority = Provider_endpoint.authority endpoint; operation; state = `Sending }
    in
    t.entries <- entry :: t.entries;
    Exn.protect
      ~finally:(fun () ->
        Eio.Cancel.protect (fun () ->
          match Connection.pending_commands connection with
          | [] -> remove t entry
          | [ original ] -> entry.state <- `Awaiting original
          | _ -> failwith "provider connection admitted more than one mutation"))
      ~f)
;;

let reconcile t endpoint connection =
  let open Result.Let_syntax in
  match find t endpoint with
  | None -> Ok None
  | Some { state = `Sending; _ } -> Error (unresolved ())
  | Some ({ state = `Awaiting original; operation; _ } as entry) ->
    let%bind () = Connection.adopt_pending connection [ original ] in
    let%map receipt = Connection.reconcile connection original in
    (match receipt with
     | Committed _ | Failed _ -> remove t entry
     | Pending _ | Missing | Unavailable -> ());
    Some (operation, receipt)
;;
