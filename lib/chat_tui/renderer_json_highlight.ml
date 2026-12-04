open Core
module Styles = Highlight_styles

let attr scope =
  Highlight_theme.attr_of_scopes Highlight_theme.github_dark ~scopes:[ scope ]
;;

let key_attr = attr "entity.name.type.json"
let string_attr = attr "string.quoted.double.json"
let number_attr = attr "constant.numeric.json"
let literal_attr = attr "constant.language.json"
let punctuation_attr = attr "punctuation.separator.json"

module Tokens = Language_highlighting.Json_tokens

let style : Tokens.role -> _ = function
  | Key -> key_attr
  | String_literal -> string_attr
  | Number -> number_attr
  | Literal -> literal_attr
  | Punctuation -> punctuation_attr
  | Plain -> Styles.empty
;;

let highlight_line line =
  let spans = ref [] in
  Tokens.iter
    line
    ~max_bytes:(String.length line)
    ~max_tokens:Int.max_value
    ~f:(fun role ~start ~stop ->
      spans := (style role, String.sub line ~pos:start ~len:(stop - start)) :: !spans);
  List.rev !spans
;;

let highlight text = String.split_lines text |> List.map ~f:highlight_line
