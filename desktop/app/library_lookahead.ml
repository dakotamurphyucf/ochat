open! Core

type 'request t =
  { request : 'request
  ; length : int
  ; digest : Digestif.SHA256.t
  }

type 'request position =
  { page : 'request t
  ; consumed : int
  }

let digest rows ~locator =
  List.map rows ~f:locator
  |> Sexp.List
  |> Sexp.to_string_mach
  |> Digestif.SHA256.digest_string
;;

let loaded request rows ~locator =
  { request; length = List.length rows; digest = digest rows ~locator }
;;

let position page ~remaining = { page; consumed = page.length - remaining }
let request position = position.page.request

let resume t rows ~locator =
  if
    List.length rows = t.page.length
    && Digestif.SHA256.equal t.page.digest (digest rows ~locator)
  then Ok (List.drop rows t.consumed)
  else
    Error
      (Agent_protocol.Error.create
         Conflict
         ~message:"This catalog page changed. Choose Refresh to start again."
         ~data:(`Object [ "refresh_required", `True ])
         ~retryable:false
         ())
;;
