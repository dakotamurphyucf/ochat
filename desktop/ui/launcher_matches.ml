open! Core

let normalized text ~trim =
  let buffer = Buffer.create (String.length text) in
  let content_end = ref 0 in
  let add scalar =
    match Uucp.Case.Map.to_lower scalar with
    | `Self -> Uutf.Buffer.add_utf_8 buffer scalar
    | `Uchars scalars -> List.iter scalars ~f:(Uutf.Buffer.add_utf_8 buffer)
  in
  Uutf.String.fold_utf_8
    (fun () _ -> function
       | `Malformed _ -> ()
       | `Uchar scalar ->
         let whitespace = trim && Uucp.White.is_white_space scalar in
         if not (whitespace && Buffer.length buffer = 0) then add scalar;
         if not whitespace then content_end := Buffer.length buffer)
    ()
    text;
  String.prefix (Buffer.contents buffer) !content_end
;;

let commands actions ~query =
  let substring = normalized query ~trim:true in
  List.filter_map actions ~f:(fun (id, labels) ->
    Option.some_if
      (String.is_empty substring
       || List.exists labels ~f:(fun label ->
         String.is_substring (normalized label ~trim:false) ~substring))
      id)
;;
