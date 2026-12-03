open! Core

external open_https : string -> bool = "ochat_provider_open_https"

let open_uri uri =
  match Uri.scheme uri, Uri.host uri, Uri.userinfo uri with
  | Some "https", Some host, None when not (String.is_empty host) ->
    open_https (Uri.to_string uri)
  | _ -> false
;;
