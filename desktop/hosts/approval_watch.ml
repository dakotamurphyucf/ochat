type status =
  | Waiting
  | Watching
  | Unavailable

type t = { mutable status : status }

let create () = { status = Waiting }

let available t =
  match t.status with
  | Watching -> true
  | Waiting | Unavailable -> false
;;

let start t ~register ~on_failure =
  match t.status with
  | Watching | Unavailable -> ()
  | Waiting ->
    let on_exit () =
      match t.status with
      | Watching ->
        t.status <- Unavailable;
        on_failure ()
      | Waiting | Unavailable -> ()
    in
    t.status <- Watching;
    (match register ~on_exit with
     | Ok () -> ()
     | Error _ -> on_exit ()
     | exception exn ->
       let backtrace = Stdlib.Printexc.get_raw_backtrace () in
       (match on_exit () with
        | () | (exception _) -> ());
       Stdlib.Printexc.raise_with_backtrace exn backtrace)
;;
