open! Core
module Choice = Agent_protocol.Session_configuration_options.Choice
module Target = Inference.Request.Target

type declaration =
  { adapter : string
  ; profile : string
  ; choices : Choice.t list
  }
[@@deriving compare, equal, sexp]

type t = declaration list [@@deriving compare, equal, sexp]

let valid_label label =
  String.length label > 0
  && String.length label <= 128
  && String.for_all label ~f:(function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' -> true
    | _ -> false)
;;

let create rows =
  let selector row = row.adapter, row.profile in
  if List.is_empty rows || List.length rows > 32
  then Error "declare between 1 and 32 adapter/profile groups"
  else if
    List.contains_dup (List.map rows ~f:selector) ~compare:[%compare: string * string]
  then Error "each adapter/profile group must be distinct"
  else if
    List.exists rows ~f:(fun row ->
      (not (valid_label row.adapter && valid_label row.profile))
      || List.is_empty row.choices
      || List.length row.choices
         > Agent_protocol.Session_configuration_options.maximum_choices
      || List.contains_dup row.choices ~compare:Choice.compare)
  then Error "each group must have valid identifiers and 1–16 distinct choices"
  else Ok rows
;;

let t_of_sexp sexp =
  match create (t_of_sexp sexp) with
  | Ok rows -> rows
  | Error message -> Sexplib.Conv.of_sexp_error message sexp
;;

let find t target =
  List.find_map t ~f:(fun row ->
    if
      String.equal row.adapter (Target.adapter target)
      && String.equal row.profile (Target.profile target)
    then Some row.choices
    else None)
;;
