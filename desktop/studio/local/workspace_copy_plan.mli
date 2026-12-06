open Core

type member =
  { path : Source.Portable_path.t
  ; contents : string
  }

type entry =
  | File of string * member
  | Directory of string * entry list

type error =
  | Invalid_member
  | Invalid_contents
  | Limit_exceeded

val component : string -> bool
val create : max_member_bytes:int -> member list -> (entry list, error) Result.t
