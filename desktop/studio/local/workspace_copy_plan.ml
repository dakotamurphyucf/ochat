open! Core
module Path = Source.Portable_path

type member =
  { path : Path.t
  ; contents : string
  }

type entry =
  | File of string * member
  | Directory of string * entry list

type error =
  | Invalid_member
  | Invalid_contents
  | Limit_exceeded

let component name = (not (String.contains name '/')) && Result.is_ok (Path.create name)

let create ~max_member_bytes members =
  let open Result.Let_syntax in
  let checkpoint = Eio.Fiber.check in
  let max_total_bytes = 8 * 1024 * 1024 in
  let%bind _, _, reversed =
    List.fold_result members ~init:(0, 0, []) ~f:(fun (count, bytes, reversed) member ->
      checkpoint ();
      let length = String.length member.contents in
      let parts = String.split (Path.to_string member.path) ~on:'/' in
      if
        count >= 128
        || length > max_member_bytes
        || length > max_total_bytes - bytes
        || List.length parts > 32
      then Error Limit_exceeded
      else if
        String.contains member.contents '\000'
        || not (String.Utf8.is_valid member.contents)
      then Error Invalid_contents
      else Ok (count + 1, bytes + length, (parts, member) :: reversed))
  in
  let rec layout members =
    let grouped =
      List.fold members ~init:String.Map.empty ~f:(fun groups (parts, member) ->
        checkpoint ();
        let component = List.hd_exn parts in
        let rest = List.tl_exn parts in
        Map.add_multi groups ~key:component ~data:(rest, member))
    in
    let names = Map.keys grouped in
    if List.contains_dup names ~compare:String.Caseless.compare
    then Error Invalid_member
    else
      Map.to_alist grouped
      |> List.map ~f:(fun (component, entries) ->
        checkpoint ();
        match entries with
        | [ ([], member) ] -> Ok (File (component, member))
        | _ when List.exists entries ~f:(fun (rest, _) -> List.is_empty rest) ->
          Error Invalid_member
        | _ ->
          let%map children = layout entries in
          Directory (component, children))
      |> Result.all
  in
  if List.is_empty members then Error Invalid_member else layout reversed
;;
