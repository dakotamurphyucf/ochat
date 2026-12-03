type home =
  | Dock
  | Tab
[@@deriving equal]

type t =
  | Hidden
  | Docked
  | Editor_tab
  | Expanded of home
[@@deriving equal]

let expanded = function
  | Expanded _ -> true
  | Docked | Editor_tab | Hidden -> false
;;

let visible = function
  | Hidden -> false
  | Docked | Editor_tab | Expanded _ -> true
;;
