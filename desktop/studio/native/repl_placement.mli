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

val expanded : t -> bool
val visible : t -> bool
