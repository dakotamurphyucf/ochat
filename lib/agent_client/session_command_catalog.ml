open! Core

module Surface = struct
  type t =
    | Launcher
    | Composer
    | Terminal
  [@@deriving equal]
end

module Id = struct
  type t =
    | Sessions
    | Attention
    | New_session
    | Runtime_hosts
    | Organize
    | Studio
    | Testing
    | Repl
    | Find
    | Details
    | Runs
    | Goals
    | Schedules
    | Skills
    | Recovery
    | Source
    | Continue
    | Cancel
    | Compact
    | Work
  [@@deriving compare, equal, sexp_of]

  let name = function
    | Sessions -> "sessions"
    | Attention -> "attention"
    | New_session -> "new"
    | Runtime_hosts -> "hosts"
    | Organize -> "organize"
    | Studio -> "studio"
    | Testing -> "testing"
    | Repl -> "repl"
    | Find -> "find"
    | Details -> "details"
    | Runs -> "runs"
    | Goals -> "goals"
    | Schedules -> "schedules"
    | Skills -> "skills"
    | Recovery -> "recovery"
    | Source -> "source"
    | Continue -> "continue"
    | Cancel -> "cancel"
    | Compact -> "compact"
    | Work -> "work"
  ;;
end

module Argument = struct
  type t =
    | No_arguments
    | Optional_find_query
  [@@deriving equal, sexp_of]
end

module Metadata = struct
  type t =
    { id : Id.t
    ; aliases : string list
    ; title : string
    ; help : string
    ; argument : Argument.t
    }
end

let composer = [ Surface.Composer; Launcher; Terminal ]
let launcher = [ Surface.Launcher ]
let terminal = [ Surface.Terminal ]

let definitions =
  let command surfaces ?(aliases = []) ?(argument = Argument.No_arguments) id title help =
    { Metadata.id; aliases; title; help; argument }, surfaces
  in
  [ command
      composer
      ~argument:Optional_find_query
      Find
      "Find in conversation"
      "Open Find in the selected conversation."
  ; command
      composer
      Details
      "Session details and model"
      "Inspect session identity, model and lifecycle."
  ; command composer Runs "Managed runs" "Open Runs in the selected session."
  ; command composer Goals "Goals" "Open Goals in the selected session."
  ; command composer Schedules "Schedules" "Open Schedules in the selected session."
  ; command composer Skills "Skills" "Open Skills in the selected session."
  ; command
      composer
      Recovery
      "Context and recovery"
      "Open Recovery in the selected session."
  ; command
      composer
      Continue
      "Continue saved history"
      "Continue the current saved conversation."
  ; command
      composer
      Cancel
      "Cancel current operation"
      "Request cancellation of the current operation."
  ; command
      composer
      Source
      "Open pinned source"
      "Open the selected session's pinned source in Agent Studio."
  ; command launcher Sessions "Session overview" "Go to the session library."
  ; command
      launcher
      Attention
      "Sessions needing input"
      "See pending requests across authorized workspaces."
  ; command launcher New_session "New session" "Choose an agent definition and runtime."
  ; command
      launcher
      Runtime_hosts
      "Runtime hosts"
      "Open connection and provider settings."
  ; command
      launcher
      Organize
      "Manage projects and collections"
      "Organize sessions on the selected runtime host."
  ; command launcher Studio "Agent Studio" "Open the ChatMD and ChatML workspace."
  ; command
      launcher
      Testing
      "Open Testing"
      "Open checks, fixtures and Live runs in Agent Studio."
  ; command launcher Repl "Open ChatML REPL" "Open the REPL panel in Agent Studio."
  ; command
      terminal
      ~aliases:[ "c"; "cmp" ]
      Compact
      "Compact context"
      "Summarize the selected session's context."
  ; command terminal ~aliases:[ "jobs" ] Work "Work" "Open the terminal Work view."
  ]
;;

let on_surface surfaces surface = List.mem surfaces surface ~equal:Surface.equal
let names (metadata : Metadata.t) = Id.name metadata.id :: metadata.aliases

let is_separator = function
  | ' ' | '\t' -> true
  | _ -> false
;;

let maximum_line_bytes = 4096

let valid_line text =
  String.length text <= maximum_line_bytes
  && String.Utf8.is_valid text
  && not
       (String.exists text ~f:(function
          | '\000' | '\r' | '\n' -> true
          | _ -> false))
;;

let word_and_argument surface text =
  let text = String.lstrip ~drop:is_separator text in
  let text =
    match surface with
    | Surface.Terminal when String.is_prefix text ~prefix:":" -> String.drop_prefix text 1
    | Terminal | Composer | Launcher -> String.chop_prefix_if_exists text ~prefix:"/"
  in
  match String.lfindi text ~f:(fun _ char -> is_separator char) with
  | None -> String.lowercase text, None
  | Some index ->
    ( String.lowercase (String.prefix text index)
    , Some (String.drop_prefix text (index + 1)) )
;;
