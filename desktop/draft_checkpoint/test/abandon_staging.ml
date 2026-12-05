open! Core
module C = Desktop_draft_checkpoint

let () =
  let home, target =
    match Array.to_list (Sys.get_argv ()) with
    | [ _; home; "body" ] -> home, `Body
    | [ _; home; "head" ] -> home, `Head
    | _ -> failwith "Expected the disposable checkpoint directory and fault step"
  in
  Mirage_crypto_rng_unix.use_default ();
  try
    Eio_main.run (fun env ->
      let store = C.create ~env ~home:(Some home) in
      let key = C.Key.studio ~identity:"abandoned revision" in
      let review = Result.ok (C.review store) |> Option.value_exn in
      let change = C.Keep { key; previous = None; contents = "interrupted fixture" } in
      ignore
        (C.For_testing.apply_with_abandoned_staging ~review store [ change ] ~target
         : (unit, C.error) result));
    failwith "The staged write did not reach the injected interruption"
  with
  | C.For_testing.Staging_interrupted -> Stdlib.exit 86
;;
