open Core
open Fixtures
module CM = Prompt.Chat_markdown
module Builtin_surface = Chatml.Chatml_builtin_surface
module Lang = Chatml.Chatml_lang
module Manager = Chat_response.Moderator_manager
module Moderation = Chat_response.Moderation
module Res = Openai.Responses
module Session = Session
module Stream = Chat_response.In_memory_stream

let selected_run ~env ~post_stream =
  let fixture =
    Inference_fixture.create
      ~namespace:"streaming-offline"
      ~default_model:"fixture"
      ~post_stream
  in
  let target =
    Inference_fixture.capture_config fixture Chat_response.Config.default
    |> Result.map_error ~f:(fun error ->
      Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error))
    |> Result.ok_or_failwith
  in
  let context =
    Inference_fixture.resolve fixture target
    |> Result.map_error ~f:(fun error ->
      Sexp.to_string_hum (Inference_runtime.Preparation_error.sexp_of_t error))
    |> Result.ok_or_failwith
  in
  Stream.run_completion_stream_in_memory_entries
    ~env
    ~inference_context:context
    ~inference_identity:(Inference_fixture.identity fixture)
    ~on_inference_attempt:ignore
    ~on_inference_completion:ignore
;;

let ok_or_fail = function
  | Ok value -> value
  | Error msg -> failwith msg
;;

let stream_custom_call ~output_index ~item_id ~call_id ~input =
  ( Res.Response_stream.Output_item_added
      { item =
          Custom_function
            { name = "echo"
            ; input = ""
            ; call_id
            ; _type = "custom_tool_call"
            ; id = Some item_id
            }
      ; output_index
      ; type_ = "response.output_item.added"
      }
  , Res.Response_stream.Output_item_done
      { item =
          Custom_function
            { name = "echo"
            ; input
            ; call_id
            ; _type = "custom_tool_call"
            ; id = Some item_id
            }
      ; output_index
      ; type_ = "response.output_item.done"
      } )
;;

let stream_message ~output_index ~item_id text =
  let message : Res.Output_message.t =
    { role = Assistant
    ; id = item_id
    ; content = [ output_text text ]
    ; status = "completed"
    ; phase = None
    ; _type = "message"
    }
  in
  let item = Res.Response_stream.Item.Output_message message in
  [ Res.Response_stream.Output_item_added
      { item; output_index; type_ = "response.output_item.added" }
  ; Res.Response_stream.Output_text_delta
      { item_id
      ; output_index
      ; content_index = 0
      ; delta = text
      ; type_ = "response.output_text.delta"
      }
  ; Res.Response_stream.Output_item_done
      { item; output_index; type_ = "response.output_item.done" }
  ]
;;

let run_entry_stream
      env
      ~namespace
      ~responses
      ~tool_tbl
      ?(parallel_tool_calls = false)
      ?(on_transcript_event = ignore)
      ?(on_history_tool_out = ignore)
      ()
  =
  let allocator =
    History_entry.Allocator.create ~namespace ~next_sequence:0 |> Result.ok_or_failwith
  in
  let responses = Queue.of_list responses in
  let post_stream ~sw:_ ~inputs:_ = Queue.dequeue_exn responses |> Stdlib.List.to_seq in
  let history =
    selected_run
      ~env
      ~allocator
      ~history:[ input_entry allocator ]
      ~on_transcript_event
      ~on_history_tool_out
      ~tools:(Some [])
      ~tool_tbl
      ~parallel_tool_calls
      ~post_stream
      ()
  in
  allocator, history
;;

let fork_test_events () =
  let added, done_ =
    stream_function_call
      ~output_index:0
      ~item_id:"fork-item"
      ~call_id:"fork-test"
      ~arguments:{|{"command":"inspect","arguments":[]}|}
  in
  let added =
    match added with
    | Res.Response_stream.Output_item_added ({ item = Function_call call; _ } as event) ->
      Res.Response_stream.Output_item_added
        { event with item = Function_call { call with name = "fork" } }
    | _ -> assert false
  in
  let done_ =
    match done_ with
    | Res.Response_stream.Output_item_done ({ item = Function_call call; _ } as event) ->
      Res.Response_stream.Output_item_done
        { event with item = Function_call { call with name = "fork" } }
    | _ -> assert false
  in
  [ [ added; done_ ]
  ; stream_message ~output_index:0 ~item_id:"child" "child-only"
  ; stream_message ~output_index:0 ~item_id:"root" "root-final"
  ]
;;

let%expect_test "fork cannot publish child history or consume the root deferred queue" =
  Eio_main.run (fun env ->
    let allocator =
      History_entry.Allocator.create ~namespace:"fork-root" ~next_sequence:0
      |> Result.ok_or_failwith
    in
    let initial = input_entry allocator in
    let deferred = input_entry allocator in
    let pending = ref [ deferred ] in
    let consumes = ref 0 in
    let safe_point_input : Stream.Safe_point_input.t =
      { consume_entries =
          (fun () ->
            Int.incr consumes;
            let entries = !pending in
            pending := [];
            Stream.Safe_point_input.user_entries entries)
      ; consume_compatibility_text = (fun () -> None)
      }
    in
    let responses = Queue.of_list (fork_test_events ()) in
    let requests = ref [] in
    let committed = ref [] in
    let post_stream ~sw:_ ~inputs =
      requests := inputs :: !requests;
      Queue.dequeue_exn responses |> Stdlib.List.to_seq
    in
    let history =
      selected_run
        ~env
        ~allocator
        ~history:[ initial ]
        ~safe_point_input
        ~on_history_item_appended:(fun entry -> committed := entry :: !committed)
        ~tools:(Some [])
        ~tool_tbl:(String.Table.create ())
        ~post_stream
        ()
    in
    [%test_eq: int] (List.length !requests) 3;
    [%test_eq: int] !consumes 2;
    assert (
      List.for_all !committed ~f:(fun entry ->
        String.equal (History_entry.Id.namespace (History_entry.id entry)) "fork-root"));
    [%test_eq: string list]
      (List.map history ~f:entry_kind)
      [ "input"; "function-call"; "function-output"; "input"; "message" ];
    assert (
      History_entry.Id.equal
        (History_entry.id (List.nth_exn history 3))
        (History_entry.id deferred)));
  [%expect {| |}]
;;

let print_items (items : Res.Item.t list) =
  List.iter items ~f:(function
    | Res.Item.Input_message message ->
      let role =
        match message.role with
        | Res.Input_message.System -> "system"
        | User -> "user"
        | Assistant -> "assistant"
        | Developer -> "developer"
      in
      let text =
        List.map message.content ~f:(function
          | Res.Input_message.Text { text; _ } -> text
          | Image { image_url; _ } -> Printf.sprintf "<image src=%S>" image_url)
        |> String.concat ~sep:"\n"
      in
      print_endline (Printf.sprintf "input %s %S" role text)
    | Res.Item.Output_message message ->
      let text =
        List.map message.content ~f:(fun content -> content.text)
        |> String.concat ~sep:"\n"
      in
      print_endline (Printf.sprintf "output %s %S" message.id text)
    | item -> print_s [%sexp (item : Res.Item.t)])
;;

let moderator_source =
  {|
    type state = { turn_count : int }
    type event = [ `Turn_start | `Turn_end ]

    let initial_state = { turn_count = 0 }

    let on_event : context -> state -> event -> state task =
      fun ctx st ev ->
        match ev with
        | `Turn_start ->
          Task.bind(Turn.prepend_system("policy"), fun ignored_turn ->
          Task.pure(st))
        | `Turn_end -> Task.pure({ turn_count = st.turn_count + 1 })
  |}
;;

let show_pending_ui_request = function
  | None -> "none"
  | Some (Manager.Ask_text { prompt }) -> "ask_text " ^ prompt
  | Some (Manager.Ask_choice { prompt; choices }) ->
    "ask_choice " ^ prompt ^ " [" ^ String.concat ~sep:", " (Array.to_list choices) ^ "]"
;;

let moderator () = moderator_of_source moderator_source

let%expect_test "prepared Driver stream retains the supplied moderator overlay" =
  Eio_main.run
  @@ fun env ->
  let source =
    {|
      type state = { seen : int }
      type event = [ `Turn_start | `Turn_end ]
      let initial_state = { seen = 0 }
      let on_event : context -> state -> event -> state task =
        fun ctx st ev ->
          match ev with
          | `Turn_start ->
            Task.bind(Turn.prepend_system("policy"), fun ignored -> Task.pure(st))
          | _ -> Task.pure(st)
    |}
  in
  let allocator =
    History_entry.Allocator.create ~namespace:"prepared-moderator" ~next_sequence:0
    |> Result.ok_or_failwith
  in
  let initial = input_entry allocator in
  let saw_policy = ref false in
  let fixture =
    Inference_fixture.create
      ~namespace:"prepared-moderator"
      ~default_model:"fixture"
      ~post_stream:(fun ~sw:_ ~inputs ->
        saw_policy
        := List.exists inputs ~f:(function
             | Res.Item.Input_message message ->
               String.equal (Res.Input_message.role_to_string message.role) "developer"
               && List.exists message.content ~f:(function
                 | Res.Input_message.Text { text; _ } ->
                   String.is_substring text ~substring:"policy"
                 | Image _ -> false)
             | _ -> false);
        stream_message ~output_index:0 ~item_id:"reply" "done" |> Stdlib.List.to_seq)
  in
  let dir = Eio.Stdenv.cwd env in
  let ctx =
    Inference_fixture.ctx
      fixture
      ~env
      ~dir
      ~tool_dir:dir
      ~cache:(Chat_response.Cache.create ~max_size:1 ())
      ()
  in
  let history =
    Chat_response.Driver.run_stream_entries
      ~ctx
      ~allocator
      ~history:[ initial ]
      ~tools:[]
      ~tool_tbl:(String.Table.create ())
      ~moderator:(Some (moderator_of_source ~allocator source))
      ~history_compaction:false
      ~response_dir:dir
      ()
  in
  print_s
    [%sexp
      (!saw_policy : bool)
    , (History_entry.Id.equal
         (History_entry.id initial)
         (History_entry.id (List.hd_exn history))
       : bool)
    , (Chat_response.Driver.assistant_text history : string)];
  [%expect {| (true true done) |}]
;;

let runtime_policy_with_budget budget =
  { Chat_response.Runtime_semantics.default_policy with budget }
;;

let print_runtime_requests requests =
  print_s [%sexp (requests : Moderation.Runtime_request.t list)]
;;

let one_shot_safe_point_input text =
  let remaining = ref (Some text) in
  Stream.Safe_point_input.
    { consume_entries = (fun () -> empty)
    ; consume_compatibility_text =
        (fun () ->
          let next = !remaining in
          remaining := None;
          next)
    }
;;

let print_tool_call = function
  | Res.Item.Function_call call ->
    print_endline (Printf.sprintf "function %s %s" call.name call.arguments)
  | Res.Item.Custom_tool_call call ->
    print_endline (Printf.sprintf "custom %s %s" call.name call.input)
  | item -> print_s [%sexp (item : Res.Item.t)]
;;

let print_synthetic_result = function
  | None -> print_endline "<none>"
  | Some (Res.Tool_output.Output.Text text) -> print_endline text
  | Some (Content parts) ->
    List.iter parts ~f:(function
      | Res.Tool_output.Output_part.Input_text { text } -> print_endline text
      | Input_image { image_url; _ } -> print_endline image_url)
;;

let print_effective_overlay_items (moderator : Stream.moderator) =
  let items = Manager.effective_items moderator.manager [] in
  List.iter items ~f:(fun item ->
    let response_item =
      ok_or_fail (Chat_response.Moderation.Item.to_response_item item)
    in
    match response_item with
    | Res.Item.Output_message msg ->
      let content =
        List.map msg.content ~f:(fun part -> part.text) |> String.concat ~sep:"\n"
      in
      print_endline (Printf.sprintf "%s assistant %S" item.id content)
    | Res.Item.Input_message msg ->
      let role = Res.Input_message.role_to_string msg.role in
      let content =
        List.filter_map msg.content ~f:(function
          | Res.Input_message.Text { text; _ } -> Some text
          | Res.Input_message.Image { image_url; _ } ->
            Some (Printf.sprintf "<image src=\"%s\" />" image_url))
        |> String.concat ~sep:"\n"
      in
      print_endline (Printf.sprintf "%s %s %S" item.id role content)
    | other ->
      print_endline
        (Printf.sprintf
           "%s json %S"
           item.id
           (Jsonaf.to_string (Res.Item.jsonaf_of_t other))))
;;

let%expect_test "prepare_turn_inputs keeps no-moderator history unchanged" =
  let history =
    [ Res.Item.Input_message
        { role = Res.Input_message.User
        ; content = [ input_text "Hello" ]
        ; _type = "message"
        }
    ; Res.Item.Output_message
        { role = Res.Output_message.Assistant
        ; id = "msg-1"
        ; content = [ output_text "Done" ]
        ; status = "completed"
        ; phase = None
        ; _type = "message"
        }
    ]
  in
  let items =
    ok_or_fail
      (Stream.prepare_turn_inputs
         ~moderator:None
         ~available_tools:[]
         ~now_ms:1
         ~history
         ())
  in
  print_items items;
  [%expect
    {|
    input user "Hello"
    output msg-1 "Done"
    |}]
;;

let%expect_test "prepare_turn_inputs applies moderator overlay before request" =
  let history =
    [ Res.Item.Input_message
        { role = Res.Input_message.User
        ; content = [ input_text "Hello" ]
        ; _type = "message"
        }
    ]
  in
  let items =
    ok_or_fail
      (Stream.prepare_turn_inputs
         ~moderator:(Some (moderator ()))
         ~available_tools:[]
         ~now_ms:1
         ~history
         ())
  in
  print_items items;
  [%expect
    {|
    input developer "policy"
    input user "Hello"
    |}]
;;

let%expect_test "prepare_turn_inputs appends safe-point input after overlay history" =
  let history =
    [ Res.Item.Input_message
        { role = Res.Input_message.User
        ; content = [ input_text "Hello" ]
        ; _type = "message"
        }
    ]
  in
  let items =
    ok_or_fail
      (Stream.prepare_turn_inputs
         ~moderator:(Some (moderator ()))
         ~safe_point_input:(one_shot_safe_point_input "safe-point")
         ~available_tools:[]
         ~now_ms:1
         ~history
         ())
  in
  print_items items;
  [%expect
    {|
    input developer "policy"
    input user "Hello"
    input developer "safe-point"
    |}]
;;

let%expect_test "finish_turn records end-of-turn state changes" =
  let moderator = moderator () in
  let history =
    [ Res.Item.Input_message
        { role = Res.Input_message.User
        ; content = [ input_text "Hello" ]
        ; _type = "message"
        }
    ; Res.Item.Output_message
        { role = Res.Output_message.Assistant
        ; id = "msg-1"
        ; content = [ output_text "Done" ]
        ; status = "completed"
        ; phase = None
        ; _type = "message"
        }
    ]
  in
  ignore
    (ok_or_fail
       (Stream.prepare_turn_inputs
          ~moderator:(Some moderator)
          ~available_tools:[]
          ~now_ms:1
          ~history
          ())
     : Res.Item.t list);
  let requests =
    ok_or_fail
      (Stream.finish_turn
         ~moderator:(Some moderator)
         ~available_tools:[]
         ~now_ms:2
         ~history)
  in
  print_runtime_requests requests;
  let snapshot = ok_or_fail (Manager.snapshot moderator.manager) in
  print_s [%sexp (snapshot.current_state : Session.Snapshot.t)];
  [%expect
    {|
    ()
    (Record ((turn_count (Int 1))))
    |}]
;;

let%expect_test "self-triggered turn budget advances up to the configured limit" =
  let budget =
    { Chat_response.Runtime_semantics.default_budget_policy with
      max_self_triggered_turns = 2
    }
  in
  let policy = runtime_policy_with_budget budget in
  let first =
    Chat_response.Runtime_semantics.next_self_triggered_turn_budget
      ~policy
      ~request_turn_budget:0
  in
  let second =
    Chat_response.Runtime_semantics.next_self_triggered_turn_budget
      ~policy
      ~request_turn_budget:1
  in
  let third =
    Chat_response.Runtime_semantics.next_self_triggered_turn_budget
      ~policy
      ~request_turn_budget:2
  in
  print_s [%sexp (first : (int, string) result)];
  print_s [%sexp (second : (int, string) result)];
  print_s [%sexp (third : (int, string) result)];
  [%expect
    {|
    (Ok 1)
    (Ok 2)
    (Error "Exceeded maximum consecutive moderator-requested turns (2).")
    |}]
;;

let%expect_test "default self-triggered turn budget preserves the old limit" =
  let policy = Chat_response.Runtime_semantics.default_policy in
  let tenth =
    Chat_response.Runtime_semantics.next_self_triggered_turn_budget
      ~policy
      ~request_turn_budget:9
  in
  let eleventh =
    Chat_response.Runtime_semantics.next_self_triggered_turn_budget
      ~policy
      ~request_turn_budget:10
  in
  print_s [%sexp (tenth : (int, string) result)];
  print_s [%sexp (eleventh : (int, string) result)];
  [%expect
    {|
    (Ok 10)
    (Error "Exceeded maximum consecutive moderator-requested turns (10).")
    |}]
;;

let%expect_test "finish_turn caps internal-event drain using the configured policy limit" =
  let runtime_policy =
    runtime_policy_with_budget
      { Chat_response.Runtime_semantics.default_budget_policy with
        max_internal_event_drain = 2
      }
  in
  let moderator =
    moderator_of_source
      ~runtime_policy
      {|
        type state = { seen : int }
        type event = [ `Turn_end | `Queued(string) ]

        let initial_state = { seen = 0 }

        let on_event : context -> state -> event -> state task =
          fun ctx st ev ->
            match ev with
            | `Turn_end -> Task.pure(st)
            | `Queued(text) ->
              Task.bind
                (Turn.append_item(Item.output_text_message("queued-" ++ to_string(st.seen), text)),
                 fun ignored_turn ->
                 Task.pure({ seen = st.seen + 1 }))
      |}
  in
  ok_or_fail
    (Manager.enqueue_internal_event
       moderator.manager
       (Lang.VVariant ("Queued", [ Lang.VString "one" ])));
  ok_or_fail
    (Manager.enqueue_internal_event
       moderator.manager
       (Lang.VVariant ("Queued", [ Lang.VString "two" ])));
  ok_or_fail
    (Manager.enqueue_internal_event
       moderator.manager
       (Lang.VVariant ("Queued", [ Lang.VString "three" ])));
  let requests =
    ok_or_fail
      (Stream.finish_turn
         ~moderator:(Some moderator)
         ~available_tools:[]
         ~now_ms:1
         ~history:[])
  in
  print_runtime_requests requests;
  print_effective_overlay_items moderator;
  let queued_after_drain =
    ok_or_fail (Manager.snapshot moderator.manager)
    |> fun snapshot ->
    List.length snapshot.Session.Moderator_snapshot.queued_internal_events
  in
  print_endline (Printf.sprintf "queued_after_drain=%d" queued_after_drain);
  [%expect
    {|
    ()
    queued-0 assistant "one"
    queued-1 assistant "two"
    queued_after_drain=1
    |}]
;;

let%expect_test
    "approval suspension blocks turn-driver progression, keeps queued work pending, and \
     is not persisted"
  =
  let source =
    {|
      type state = { approved : string }
      type event = [ `Turn_start | `Queued(string) ]

      let initial_state = { approved = "" }

      let on_event : context -> state -> event -> state task =
        fun ctx st ev ->
          match ev with
          | `Turn_start ->
            Task.bind(Runtime.emit(`Queued("buffered")), fun ignored_emit ->
            Task.bind(Approval.ask_text("continue?"), fun answer ->
            Task.pure({ approved = answer })))
          | `Queued(text) ->
            Task.bind
              (Turn.append_item(Item.output_text_message("queued-" ++ text, text)),
               fun ignored_turn ->
               Task.pure(st))
    |}
  in
  let moderator =
    moderator_of_source ~surface:Chatml.Chatml_builtin_surface.ui_moderator_surface source
  in
  (match
     Stream.prepare_turn_inputs
       ~moderator:(Some moderator)
       ~available_tools:[]
       ~now_ms:1
       ~history:[]
       ()
   with
   | Ok _ -> print_endline "unexpected prepare_turn_inputs success"
   | Error msg -> print_endline msg);
  print_endline
    ("pending=" ^ show_pending_ui_request (Manager.pending_ui_request moderator.manager));
  (match Manager.snapshot moderator.manager with
   | Ok _ -> print_endline "unexpected pending snapshot success"
   | Error msg -> print_endline msg);
  ok_or_fail
    (Manager.enqueue_internal_event
       moderator.manager
       (Lang.VVariant ("Queued", [ Lang.VString "host" ])));
  (match Manager.snapshot moderator.manager with
   | Ok _ -> print_endline "unexpected queued pending snapshot success"
   | Error msg -> print_endline msg);
  (match
     Stream.finish_turn
       ~moderator:(Some moderator)
       ~available_tools:[]
       ~now_ms:2
       ~history:[]
   with
   | Ok _ -> print_endline "unexpected finish_turn success"
   | Error msg -> print_endline msg);
  let resumed =
    ok_or_fail (Manager.resume_ui_request moderator.manager ~response:" approved ")
  in
  print_s [%sexp (List.length resumed : int)];
  let resumed_snapshot = ok_or_fail (Manager.snapshot moderator.manager) in
  print_s [%sexp (resumed_snapshot.current_state : Session.Snapshot.t)];
  print_endline
    (Printf.sprintf
       "queued_after_resume=%d"
       (List.length resumed_snapshot.queued_internal_events));
  ignore
    (ok_or_fail
       (Manager.drain_internal_events
          moderator.manager
          ~session_id:"session-1"
          ~now_ms:3
          ~history:[]
          ~available_tools:[]
          ~session_meta:`Null)
     : Moderation.Outcome.t list);
  print_effective_overlay_items moderator;
  [%expect
    {|
    Session is waiting for UI input.
    pending=ask_text continue?
    Cannot snapshot moderator while approval is suspended.
    Cannot snapshot moderator while approval is suspended.
    Session is waiting for UI input.
    1
    (Record ((approved (String approved))))
    queued_after_resume=2
    queued-host assistant "host"
    queued-buffered assistant "buffered"
    |}]
;;

let%expect_test "turn_end leaves deferred safe-point input for the next turn start" =
  let history =
    [ Res.Item.Input_message
        { role = Res.Input_message.User
        ; content = [ input_text "Hello" ]
        ; _type = "message"
        }
    ]
  in
  let remaining = ref [ "later" ] in
  let safe_point_input =
    Stream.Safe_point_input.
      { consume_entries = (fun () -> empty)
      ; consume_compatibility_text =
          (fun () ->
            match !remaining with
            | [] -> None
            | text :: rest ->
              remaining := rest;
              Some text)
      }
  in
  ignore
    (ok_or_fail
       (Stream.finish_turn ~moderator:None ~available_tools:[] ~now_ms:1 ~history)
     : Moderation.Runtime_request.t list);
  print_s [%sexp (List.length !remaining : int)];
  ignore
    (ok_or_fail
       (Stream.prepare_turn_inputs
          ~moderator:None
          ~safe_point_input
          ~available_tools:[]
          ~now_ms:2
          ~history
          ())
     : Res.Item.t list);
  print_s [%sexp (List.length !remaining : int)];
  [%expect
    {|
    1
    0
    |}]
;;

let%expect_test "moderate_tool_call can reject a tool call with a synthetic response" =
  let moderator =
    moderator_of_source
      {|
        type state = { seen : int }
        type event = [ `Pre_tool_call(tool_call) ]

        let initial_state = { seen = 0 }

        let on_event : context -> state -> event -> state task =
          fun ctx st ev ->
            match ev with
            | `Pre_tool_call(call) ->
              (match call.name with
               | "blocked" ->
                 Task.bind(Tool.reject("denied"), fun ignored ->
                 Task.pure(st))
               | _ ->
                 Task.bind(Tool.approve(), fun ignored ->
                 Task.pure(st)))
      |}
  in
  let call =
    ok_or_fail
      (Stream.moderate_tool_call
         ~moderator:(Some moderator)
         ~available_tools:[]
         ~now_ms:1
         ~history:[]
         ~kind:Chat_response.Tool_call.Kind.Function
         ~name:"blocked"
         ~payload:{|{"q":"ocaml"}|}
         ~call_id:"call-1"
         ~item_id:(Some "item-1"))
  in
  print_tool_call call.call_item;
  print_synthetic_result call.synthetic_result;
  [%expect
    {|
    function blocked {"q":"ocaml"}
    denied
    |}]
;;

let%expect_test "moderate_tool_call can explicitly approve a tool call" =
  let moderator =
    moderator_of_source
      {|
        type state = { seen : int }
        type event = [ `Pre_tool_call(tool_call) ]

        let initial_state = { seen = 0 }

        let on_event : context -> state -> event -> state task =
          fun ctx st ev ->
            match ev with
            | `Pre_tool_call(call) ->
              Task.bind(Tool.approve(), fun ignored ->
              Task.pure(st))
      |}
  in
  let call =
    ok_or_fail
      (Stream.moderate_tool_call
         ~moderator:(Some moderator)
         ~available_tools:[]
         ~now_ms:1
         ~history:[]
         ~kind:Chat_response.Tool_call.Kind.Function
         ~name:"allowed"
         ~payload:{|{"q":"ocaml"}|}
         ~call_id:"call-1"
         ~item_id:(Some "item-1"))
  in
  print_tool_call call.call_item;
  print_synthetic_result call.synthetic_result;
  print_runtime_requests call.runtime_requests;
  [%expect
    {|
    function allowed {"q":"ocaml"}
    <none>
    ()
    |}]
;;

let%expect_test "moderate_tool_call can rewrite and redirect tool invocations" =
  let moderator =
    moderator_of_source
      {|
        type state = { seen : int }
        type event = [ `Pre_tool_call(tool_call) ]

        let initial_state = { seen = 0 }

        let on_event : context -> state -> event -> state task =
          fun ctx st ev ->
            match ev with
            | `Pre_tool_call(call) ->
              (match call.name with
               | "rewrite" ->
                 Task.bind(Tool.rewrite_args(Json.parse("{\"mode\":\"safe\"}")), fun ignored ->
                 Task.pure(st))
               | "redirect" ->
                 Task.bind
                   (Tool.redirect("other", Json.parse("{\"mode\":\"safe\"}")),
                    fun ignored ->
                    Task.pure(st))
               | _ ->
                 Task.bind(Tool.approve(), fun ignored ->
                 Task.pure(st)))
      |}
  in
  let rewritten =
    ok_or_fail
      (Stream.moderate_tool_call
         ~moderator:(Some moderator)
         ~available_tools:[]
         ~now_ms:1
         ~history:[]
         ~kind:Chat_response.Tool_call.Kind.Function
         ~name:"rewrite"
         ~payload:{|{"mode":"fast"}|}
         ~call_id:"call-1"
         ~item_id:(Some "item-1"))
  in
  print_tool_call rewritten.call_item;
  let redirected =
    ok_or_fail
      (Stream.moderate_tool_call
         ~moderator:(Some moderator)
         ~available_tools:[]
         ~now_ms:2
         ~history:[]
         ~kind:Chat_response.Tool_call.Kind.Function
         ~name:"redirect"
         ~payload:{|{"mode":"fast"}|}
         ~call_id:"call-2"
         ~item_id:(Some "item-2"))
  in
  print_tool_call redirected.call_item;
  [%expect
    {|
    function rewrite {"mode":"safe"}
    function other {"mode":"safe"}
    |}]
;;

let%expect_test
    "handle_tool_result drains internal events and surfaces compaction requests"
  =
  let moderator =
    moderator_of_source
      {|
        type state = { seen : string array }
        type event =
          [ `Post_tool_response(tool_result) | `Queued(string) | `Item_appended(item) ]

        let initial_state = { seen = Array.make(0, "") }

        let on_event : context -> state -> event -> state task =
          fun ctx st ev ->
            match ev with
            | `Post_tool_response(result) ->
              Task.bind(Runtime.request_compaction(), fun ignored_compaction ->
              Task.bind(Runtime.emit(`Queued("later")), fun ignored_emit ->
              Task.pure({ seen = [ result.call_id ] })))
            | `Item_appended(_) ->
              Task.pure(st)
            | `Queued(_) ->
              Task.bind
                (Turn.append_message
                   ({ id = "synthetic-queued"
                    ; value =
                        Json.parse("{\"type\":\"message\",\"role\":\"assistant\",\"id\":\"synthetic-queued\",\"content\":[{\"annotations\":[],\"text\":\"queued\",\"type\":\"output_text\"}],\"status\":\"completed\"}")
                    }),
                 fun ignored_turn ->
                 Task.pure(st))
      |}
  in
  let item =
    Chat_response.Tool_call.output_item
      ~kind:Chat_response.Tool_call.Kind.Function
      ~call_id:"call-1"
      ~output:(Res.Tool_output.Output.Text {|{"ok":true}|})
  in
  let requests =
    ok_or_fail
      (Stream.handle_tool_result
         ~moderator:(Some moderator)
         ~available_tools:[]
         ~now_ms:1
         ~history:[ item ]
         ~name:"search"
         ~kind:Chat_response.Tool_call.Kind.Function
         ~item)
  in
  print_runtime_requests requests;
  let items = Manager.effective_items moderator.manager [] in
  List.iter items ~f:(fun item ->
    let response_item =
      ok_or_fail (Chat_response.Moderation.Item.to_response_item item)
    in
    match response_item with
    | Res.Item.Output_message msg ->
      let content =
        List.map msg.content ~f:(fun part -> part.text) |> String.concat ~sep:"\n"
      in
      print_endline (Printf.sprintf "%s assistant %S" item.id content)
    | Res.Item.Input_message msg ->
      let role = Res.Input_message.role_to_string msg.role in
      let content =
        List.filter_map msg.content ~f:(function
          | Res.Input_message.Text { text; _ } -> Some text
          | Res.Input_message.Image { image_url; _ } ->
            Some (Printf.sprintf "<image src=\"%s\" />" image_url))
        |> String.concat ~sep:"\n"
      in
      print_endline (Printf.sprintf "%s %s %S" item.id role content)
    | other ->
      print_endline
        (Printf.sprintf
           "%s json %S"
           item.id
           (Jsonaf.to_string (Res.Item.jsonaf_of_t other))));
  [%expect
    {|
    (Request_compaction)
    synthetic-queued assistant "queued"
    |}]
;;

let%expect_test "handle_tool_result surfaces end-session requests without crashing" =
  let moderator =
    moderator_of_source
      {|
        type state = { seen : int }
        type event = [ `Post_tool_response(tool_result) ]

        let initial_state = { seen = 0 }

        let on_event : context -> state -> event -> state task =
          fun ctx st ev ->
            match ev with
            | `Post_tool_response(result) ->
              Task.bind(Runtime.end_session("done"), fun ignored_end ->
              Task.pure({ seen = st.seen + 1 }))
      |}
  in
  let item =
    Chat_response.Tool_call.output_item
      ~kind:Chat_response.Tool_call.Kind.Function
      ~call_id:"call-1"
      ~output:(Res.Tool_output.Output.Text {|{"ok":true}|})
  in
  let requests =
    ok_or_fail
      (Stream.handle_tool_result
         ~moderator:(Some moderator)
         ~available_tools:[]
         ~now_ms:1
         ~history:[ item ]
         ~name:"search"
         ~kind:Chat_response.Tool_call.Kind.Function
         ~item)
  in
  print_runtime_requests requests;
  [%expect {| ((End_session done)) |}]
;;

let%expect_test "handle_tool_result emits item_appended for canonical tool-output items" =
  let moderator =
    moderator_of_source
      {|
        type state = { count : int }
        type event =
          [ `Item_appended(item)
          | `Pre_tool_call(tool_call)
          | `Post_tool_response(tool_result)
          ]

        let initial_state = { count = 0 }

        let first_text : string array -> string =
          fun parts ->
            if Array.length(parts) == 0 then "" else Array.get(parts, 0)

        let on_event : context -> state -> event -> state task =
          fun ctx st ev ->
            match ev with
            | `Item_appended(item) ->
              let summary = Item.id(item) ++ ":" ++ first_text(Item.text_parts(item)) in
              Task.bind
                (Turn.append_item(Item.output_text_message("seen-" ++ to_string(st.count), summary)),
                 fun ignored_turn ->
                 Task.pure({ count = st.count + 1 }))
            | `Pre_tool_call(call) ->
              Task.bind(Tool.approve(), fun ignored_tool ->
              Task.pure(st))
            | `Post_tool_response(result) ->
              Task.pure(st)
      |}
  in
  let output_item =
    Chat_response.Tool_call.output_item
      ~kind:Chat_response.Tool_call.Kind.Function
      ~call_id:"call-1"
      ~output:(Res.Tool_output.Output.Text "tool-result")
  in
  ignore
    (ok_or_fail
       (Stream.handle_tool_result
          ~moderator:(Some moderator)
          ~available_tools:[]
          ~now_ms:2
          ~history:[ output_item ]
          ~name:"search"
          ~kind:Chat_response.Tool_call.Kind.Function
          ~item:output_item)
     : Moderation.Runtime_request.t list);
  print_effective_overlay_items moderator;
  [%expect
    {|
    seen-0 assistant "host-message-1:tool-result"
    |}]
;;

let%expect_test "conflicting tool moderation outcomes fail clearly" =
  let moderator =
    moderator_of_source
      {|
        type state = { seen : int }
        type event = [ `Pre_tool_call(tool_call) ]

        let initial_state = { seen = 0 }

        let on_event : context -> state -> event -> state task =
          fun ctx st ev ->
            match ev with
            | `Pre_tool_call(call) ->
              Task.bind(Tool.approve(), fun ignored_approve ->
              Task.bind(Tool.reject("denied"), fun ignored_reject ->
              Task.pure(st)))
      |}
  in
  (match
     Stream.moderate_tool_call
       ~moderator:(Some moderator)
       ~available_tools:[]
       ~now_ms:1
       ~history:[]
       ~kind:Chat_response.Tool_call.Kind.Function
       ~name:"blocked"
       ~payload:{|{"q":"ocaml"}|}
       ~call_id:"call-1"
       ~item_id:(Some "item-1")
   with
   | Ok _ -> print_endline "unexpected success"
   | Error msg -> print_endline msg);
  [%expect {| Expected at most one tool moderation action for a single host event. |}]
;;

let%expect_test "finish_turn surfaces request_turn emitted during turn_end" =
  let moderator =
    moderator_of_source
      {|
        type state = { seen : int }
        type event = [ `Turn_end ]

        let initial_state = { seen = 0 }

        let on_event : context -> state -> event -> state task =
          fun ctx st ev ->
            match ev with
            | `Turn_end ->
              Task.bind(Runtime.request_turn(), fun ignored ->
              Task.pure({ seen = 1 }))
      |}
  in
  let history =
    [ Res.Item.Input_message
        { role = Res.Input_message.User
        ; content = [ input_text "Hello" ]
        ; _type = "message"
        }
    ]
  in
  let requests =
    ok_or_fail
      (Stream.finish_turn
         ~moderator:(Some moderator)
         ~available_tools:[]
         ~now_ms:1
         ~history)
  in
  print_runtime_requests requests;
  [%expect {| (Request_turn) |}]
;;

let%expect_test "raw stream observers are isolated independently" =
  let seen = Queue.create () in
  Stream.For_testing.notify_each
    [ (fun value ->
        Queue.enqueue seen ("first " ^ value);
        failwith "observer")
    ; (fun value -> Queue.enqueue seen ("second " ^ value))
    ]
    "event";
  Queue.iter seen ~f:print_endline;
  [%expect
    {|
    first event
    second event
    |}]
;;

let%expect_test "raw stream observer cancellation propagates" =
  (try
     Stream.For_testing.notify_each
       [ (fun () -> raise (Eio.Cancel.Cancelled (Failure "cancelled"))) ]
       ()
   with
   | Eio.Cancel.Cancelled _ -> print_endline "cancelled");
  [%expect {| cancelled |}]
;;

let%expect_test "canonical tool output callback failures propagate" =
  let check kind ~on_fn_out ~on_tool_out =
    try
      Stream.For_testing.emit_tool_output
        ~on_fn_out
        ~on_tool_out
        ~kind
        ~call_id:"call"
        ~result:(Res.Tool_output.Output.Text "result")
      |> ignore;
      print_endline "unexpected success"
    with
    | Failure message -> print_endline message
  in
  check `Function ~on_fn_out:(fun _ -> failwith "on_fn_out") ~on_tool_out:ignore;
  check `Function ~on_fn_out:ignore ~on_tool_out:(fun _ -> failwith "on_tool_out");
  check `Custom ~on_fn_out:ignore ~on_tool_out:(fun _ -> failwith "custom on_tool_out");
  [%expect
    {|
    on_fn_out
    on_tool_out
    custom on_tool_out
    |}]
;;

let%expect_test "stream identity survives event order and finalization" =
  Eio_main.run
  @@ fun env ->
  let tool_tbl : (string, Ochat_function.runner) Hashtbl.t =
    Hashtbl.create (module String)
  in
  let history_events = Queue.create () in
  let message_events = stream_message ~output_index:0 ~item_id:"message-1" "done" in
  let reordered =
    match message_events with
    | [ added; delta; done_ ] -> [ delta; done_; added; done_ ]
    | _ -> assert false
  in
  let allocator, history =
    run_entry_stream
      env
      ~namespace:"message-order"
      ~responses:[ reordered ]
      ~tool_tbl
      ~on_transcript_event:(Queue.enqueue history_events)
      ()
  in
  let item_keys =
    Queue.to_list history_events
    |> List.filter_map ~f:(fun event ->
      match Transcript.Stream.view event with
      | Item_announced item | Item_finalized { item; _ } ->
        Some (Transcript.Item.key item)
      | Changed { target = Content part; _ } | Part_announced part ->
        Some (Transcript.Item.key part.item)
      | _ -> None)
  in
  assert (List.for_all item_keys ~f:(Transcript.Item.Key.equal (List.hd_exn item_keys)));
  let finalized_ids =
    Queue.to_list history_events
    |> List.filter_map ~f:(fun event ->
      match Transcript.Stream.view event with
      | Item_finalized { entry; _ } ->
        Some (History_entry.Id.sequence (History_entry.id entry))
      | _ -> None)
  in
  let final_message =
    List.find_exn history ~f:(fun entry -> String.equal (entry_kind entry) "message")
  in
  print_s
    [%sexp
      (finalized_ids : int list)
    , (History_entry.Id.sequence (History_entry.id final_message) : int)
    , (List.map history ~f:entry_kind : string list)
    , (History_entry.Allocator.next_sequence allocator : int)];
  [%expect {| ((1) 1 (input message) 2) |}]
;;

let%expect_test "tool completion before added executes once with stable identities" =
  Eio_main.run
  @@ fun env ->
  let executions = ref 0 in
  let tool_tbl : (string, Ochat_function.runner) Hashtbl.t =
    Hashtbl.create (module String)
  in
  Hashtbl.set tool_tbl ~key:"echo" ~data:(fun ~invocation:_ payload ->
    Int.incr executions;
    Res.Tool_output.Output.Text payload);
  let added, done_ =
    stream_function_call
      ~output_index:0
      ~item_id:"function-1"
      ~call_id:"call-1"
      ~arguments:{|{"x":1}|}
  in
  let callbacks = Queue.create () in
  let _, history =
    run_entry_stream
      env
      ~namespace:"early-tool"
      ~responses:
        [ [ done_; added; done_; added ]
        ; stream_message ~output_index:0 ~item_id:"message-2" "complete"
        ]
      ~tool_tbl
      ~on_history_tool_out:(Queue.enqueue callbacks)
      ()
  in
  let call =
    List.find_exn history ~f:(fun entry ->
      String.equal (entry_kind entry) "function-call")
  in
  let output =
    List.find_exn history ~f:(fun entry ->
      String.equal (entry_kind entry) "function-output")
  in
  let callback = Queue.dequeue_exn callbacks in
  let call_id item =
    match item with
    | Res.Item.Function_call call -> call.call_id
    | Function_call_output output -> output.call_id
    | _ -> failwith "Expected function call occurrence"
  in
  print_s
    [%sexp
      (!executions : int)
    , (List.map history ~f:entry_kind : string list)
    , (History_entry.Id.equal (History_entry.id call) (History_entry.id output) : bool)
    , (String.equal
         (call_id (Openai.Responses_history.item_exn call))
         (call_id (Openai.Responses_history.item_exn output))
       : bool)
    , (History_entry.Id.equal (History_entry.id callback) (History_entry.id output)
       : bool)];
  [%expect {| (1 (input function-call function-output message) false true true) |}]
;;

let%expect_test "parallel mixed tools keep schedule order and distinct identities" =
  Eio_main.run
  @@ fun env ->
  let tool_tbl : (string, Ochat_function.runner) Hashtbl.t =
    Hashtbl.create (module String)
  in
  Hashtbl.set tool_tbl ~key:"echo" ~data:(fun ~invocation:_ payload ->
    Res.Tool_output.Output.Text payload);
  let function_added, function_done =
    stream_function_call
      ~output_index:0
      ~item_id:"function-1"
      ~call_id:"call-f"
      ~arguments:"function"
  in
  let custom_added, custom_done =
    stream_custom_call
      ~output_index:1
      ~item_id:"custom-1"
      ~call_id:"call-c"
      ~input:"custom"
  in
  let callback_ids = Queue.create () in
  let _, history =
    run_entry_stream
      env
      ~namespace:"mixed-tools"
      ~responses:
        [ [ function_added; custom_added; function_done; custom_done ]
        ; stream_message ~output_index:0 ~item_id:"message-3" "complete"
        ]
      ~tool_tbl
      ~parallel_tool_calls:true
      ~on_history_tool_out:(fun entry ->
        Queue.enqueue callback_ids (History_entry.Id.sequence (History_entry.id entry)))
      ()
  in
  let ids =
    List.map history ~f:(fun entry -> History_entry.Id.sequence (History_entry.id entry))
  in
  print_s
    [%sexp
      (List.map history ~f:entry_kind : string list)
    , (ids : int list)
    , (Queue.to_list callback_ids : int list)];
  [%expect
    {|
    ((input function-call custom-call function-output custom-output message)
     (0 1 2 3 4 5) (3 4))
    |}]
;;

let batch_tool_events call_ids =
  List.concat_mapi call_ids ~f:(fun output_index call_id ->
    let added, done_ =
      stream_function_call
        ~output_index
        ~item_id:("item-" ^ call_id)
        ~call_id
        ~arguments:(Jsonaf.to_string (`String call_id))
    in
    [ added; done_ ])
;;

let batch_runner env ~namespace =
  let allocator =
    History_entry.Allocator.create ~namespace ~next_sequence:0 |> ok_or_fail
  in
  selected_run ~env ~allocator ~history:[ input_entry allocator ] ~tools:(Some [])
;;

let%expect_test "operation barrier preserves sibling concurrency and canonical order" =
  Eio_main.run
  @@ fun env ->
  let ids = [ "left-1"; "left-2"; "approve-1"; "right-1"; "right-2"; "approve-2" ] in
  let observed = Queue.create () in
  let left, release_left = Eio.Promise.create () in
  let right, release_right = Eio.Promise.create () in
  let ingested = ref false in
  let waiting = ref false in
  let prior_hooks id =
    [%test_eq: string list]
      (List.take_while ids ~f:(fun candidate -> not (String.equal candidate id)))
      (Queue.to_list observed)
  in
  let handlers : Stream.moderator_event_handlers =
    { before_model_call = (fun () -> Ok ())
    ; handle =
        (fun ~history:_ ~available_tools:_ ~now_ms:_ ~event ->
          assert (not !waiting);
          match event with
          | Pre_tool_call { id = ("approve-1" | "approve-2") as id; _ } ->
            Ok
              (Some
                 { Moderation.Outcome.empty with
                   tool_moderation = Some (Redirect ("approval", `String id))
                 })
          | Post_tool_response { call_id; _ } ->
            Eio.Fiber.yield ();
            assert (not !waiting);
            Queue.enqueue observed call_id;
            Ok None
          | _ -> Ok None)
    ; drain = (fun ~history:_ ~available_tools:_ ~now_ms:_ ~max_events:_ -> Ok [])
    }
  in
  let tool_tbl = String.Table.create () in
  let run ~invocation:_ payload =
    let id = Jsonaf.of_string payload |> Jsonaf.string_exn in
    assert (not !waiting);
    (match id with
     | "left-1" -> Eio.Promise.await left
     | "left-2" -> Eio.Promise.resolve release_left ()
     | "right-1" ->
       prior_hooks id;
       Eio.Promise.await right
     | "right-2" -> Eio.Promise.resolve release_right ()
     | _ -> ());
    Res.Tool_output.Output.Text id
  in
  List.iter [ "echo"; "approval" ] ~f:(fun key -> Hashtbl.set tool_tbl ~key ~data:run);
  let requests = ref 0 in
  let post_stream ~sw:_ ~inputs =
    Int.incr requests;
    match !requests with
    | 1 ->
      Seq.append
        (Stdlib.List.to_seq (batch_tool_events ids))
        (fun () ->
           Eio.Promise.await left;
           ingested := true;
           Seq.Nil)
    | 2 ->
      let outputs =
        List.filter_map inputs ~f:(function
          | Res.Item.Function_call_output { call_id; output = Text result; _ } ->
            [%test_eq: string] call_id result;
            Some call_id
          | Function_call_output _ -> failwith "unexpected tool output shape"
          | _ -> None)
      in
      [%test_eq: string list] ids outputs;
      Stdlib.List.to_seq (stream_message ~output_index:0 ~item_id:"complete" "complete")
    | _ -> failwith "unexpected inference request"
  in
  ignore
    (batch_runner
       env
       ~namespace:"approval-batch"
       ~tool_tbl
       ~moderator:{ (moderator ()) with event_handlers = Some handlers }
       ~tool_batch_order:(fun ~name ->
         if String.equal name "approval" then Operation_barrier else Concurrent)
       ~authorize_tool:(fun ~kind:_ ~name ~payload:_ ~call_id ->
         if String.equal name "approval"
         then (
           assert !ingested;
           prior_hooks call_id;
           waiting := true;
           Eio.Fiber.yield ();
           waiting := false))
       ~post_stream
       ()
     : History_entry.t list);
  [%test_eq: int] 2 !requests;
  print_s [%sexp (Queue.to_list observed : string list)];
  [%expect {| (left-1 left-2 approve-1 right-1 right-2 approve-2) |}]
;;

let%expect_test
    "operation barrier retires parked effects on unwind and preserves serial mode"
  =
  Eio_main.run (fun env ->
    List.iter [ `Provider; `Authorization; `Cancellation; `Serial ] ~f:(fun mode ->
      Eio.Switch.run (fun sw ->
        let entered, notify = Eio.Promise.create () in
        let effects = Queue.create () in
        let classified = ref false in
        let exception Rejected in
        let tool_tbl = String.Table.create () in
        Hashtbl.set tool_tbl ~key:"echo" ~data:(fun ~invocation:_ payload ->
          Queue.enqueue effects payload;
          Res.Tool_output.Output.Text payload);
        let events = batch_tool_events [ "approval"; "follower" ] |> Stdlib.List.to_seq in
        let requests = ref 0 in
        let run sw =
          ignore
            (batch_runner
               env
               ~namespace:"approval-unwind"
               ~sw
               ~tool_tbl
               ~parallel_tool_calls:
                 (match mode with
                  | `Serial -> false
                  | _ -> true)
               ~tool_batch_order:(fun ~name:_ ->
                 if !classified
                 then Concurrent
                 else (
                   classified := true;
                   Operation_barrier))
               ~authorize_tool:(fun ~kind:_ ~name:_ ~payload:_ ~call_id ->
                 if String.equal call_id "approval"
                 then (
                   Eio.Promise.resolve notify ();
                   match mode with
                   | `Cancellation -> Eio.Fiber.await_cancel ()
                   | `Provider | `Authorization -> raise Rejected
                   | `Serial -> ()))
               ~post_stream:(fun ~sw:_ ~inputs:_ ->
                 Int.incr requests;
                 match !requests, mode with
                 | 1, `Provider -> Seq.append events (fun () -> raise Rejected)
                 | 1, _ -> events
                 | 2, `Serial ->
                   Stdlib.List.to_seq
                     (stream_message ~output_index:0 ~item_id:"complete" "complete")
                 | _ -> failwith "unexpected inference request")
               ()
             : History_entry.t list)
        in
        match mode with
        | (`Provider | `Authorization) as failure ->
          (* The exception is caught inside the caller-owned switch. *)
          (match run sw with
           | exception Rejected -> ()
           | () -> failwith "expected original failure");
          assert (Queue.is_empty effects);
          (match failure with
           | `Provider -> assert (not (Eio.Promise.is_resolved entered))
           | `Authorization -> assert (Eio.Promise.is_resolved entered))
        | `Cancellation ->
          Eio.Fiber.first
            (fun () ->
               Eio.Switch.run run;
               failwith "expected cancellation")
            (fun () -> Eio.Promise.await entered);
          assert (Queue.is_empty effects)
        | `Serial ->
          run sw;
          assert (not !classified);
          [%test_eq: string list]
            [ {|"approval"|}; {|"follower"|} ]
            (Queue.to_list effects))));
  [%expect {| |}]
;;

let%expect_test "native execution stops when authorization yields to session termination" =
  Eio_main.run
  @@ fun env ->
  let moderator =
    moderator_of_source
      {|
    let initial_state = 0
    let on_event = fun ctx state event -> match event with
    | `Stop -> Task.bind(Runtime.end_session("done"), fun ignored -> Task.pure(state))
    | _ -> Task.pure(state)
  |}
  in
  let allocator =
    History_entry.Allocator.create ~namespace:"native-stop" ~next_sequence:0 |> ok_or_fail
  in
  let added, done_ =
    stream_function_call
      ~output_index:0
      ~item_id:"native-stop-item"
      ~call_id:"native-stop-call"
      ~arguments:"null"
  in
  let ran = ref 0
  and authorized = ref 0
  and requests = ref 0 in
  let tool_tbl = String.Table.create () in
  Hashtbl.set tool_tbl ~key:"echo" ~data:(fun ~invocation:_ _ ->
    Int.incr ran;
    Res.Tool_output.Output.Text "unexpected");
  let history =
    selected_run
      ~env
      ~allocator
      ~history:[ input_entry allocator ]
      ~tools:(Some [])
      ~tool_tbl
      ~moderator
      ~authorize_tool:(fun ~kind:_ ~name:_ ~payload:_ ~call_id:_ ->
        Int.incr authorized;
        Eio.Fiber.yield ();
        Manager.handle_event
          moderator.manager
          ~session_id:moderator.session_id
          ~now_ms:0
          ~history:[]
          ~available_tools:[]
          ~session_meta:`Null
          ~event:
            (Chat_response.Moderation.Event.Internal_event
               (Chatml.Chatml_lang.VVariant ("Stop", [])))
        |> ok_or_fail
        |> ignore)
      ~post_stream:(fun ~sw:_ ~inputs:_ ->
        Int.incr requests;
        assert (!requests = 1);
        Stdlib.List.to_seq [ added; done_ ])
      ()
  in
  print_s
    [%sexp
      (!authorized : int)
    , (!ran : int)
    , (!requests : int)
    , (List.map history ~f:entry_kind : string list)];
  [%expect {| (1 0 1 (input function-call function-output)) |}]
;;

let%expect_test "queued user entry follows tool output in the next request" =
  Eio_main.run
  @@ fun env ->
  let allocator =
    History_entry.Allocator.create ~namespace:"mid-turn-user" ~next_sequence:0
    |> Result.ok_or_failwith
  in
  let initial = input_entry allocator in
  let queued_user =
    Openai.Responses_history.create
      ~allocator
      (Res.Item.Input_message
         { role = User
         ; content = [ input_text "steer the next completion" ]
         ; _type = "message"
         })
    |> Result.ok_or_failwith
  in
  let pending = ref [ queued_user ] in
  let safe_point_input =
    Stream.Safe_point_input.
      { consume_entries =
          (fun () ->
            let entries = !pending in
            pending := [];
            user_entries entries)
      ; consume_compatibility_text = (fun () -> None)
      }
  in
  let tool_tbl : (string, Ochat_function.runner) Hashtbl.t =
    Hashtbl.create (module String)
  in
  Hashtbl.set tool_tbl ~key:"echo" ~data:(fun ~invocation:_ payload ->
    Res.Tool_output.Output.Text payload);
  let added, done_ =
    stream_function_call
      ~output_index:0
      ~item_id:"mid-turn-call"
      ~call_id:"mid-turn-call-id"
      ~arguments:"tool result"
  in
  let request_kinds = Queue.create () in
  let attempt = ref 0 in
  let post_stream ~sw:_ ~inputs =
    Int.incr attempt;
    Queue.enqueue
      request_kinds
      (List.map inputs ~f:(function
         | Res.Item.Input_message { role = User; content = Text { text; _ } :: _; _ } ->
           "user:" ^ text
         | Function_call _ -> "function-call"
         | Function_call_output _ -> "function-output"
         | _ -> "other"));
    if Int.equal !attempt 1
    then Stdlib.List.to_seq [ added; done_ ]
    else
      stream_message ~output_index:0 ~item_id:"mid-turn-final" "finished"
      |> Stdlib.List.to_seq
  in
  let history =
    selected_run
      ~env
      ~allocator
      ~history:[ initial ]
      ~safe_point_input
      ~tools:(Some [])
      ~tool_tbl
      ~post_stream
      ()
  in
  print_s
    [%sexp
      (Queue.to_list request_kinds : string list list)
    , (List.map history ~f:entry_kind : string list)
    , (List.exists history ~f:(fun entry ->
         History_entry.Id.equal (History_entry.id entry) (History_entry.id queued_user))
       : bool)];
  [%expect
    {|
    (((user:hello)
      (user:hello function-call function-output "user:steer the next completion"))
     (input function-call function-output input message) true)
    |}]
;;

let%expect_test "selected stream parsing failure propagates without an implicit retry" =
  Eio_main.run
  @@ fun env ->
  let allocator =
    History_entry.Allocator.create ~namespace:"retry-stream" ~next_sequence:0
    |> Result.ok_or_failwith
  in
  let attempts = ref 0 in
  let observed = Queue.create () in
  let post_stream ~sw:_ ~inputs:_ =
    Int.incr attempts;
    fun () ->
      raise
        (Res.Response_stream_parsing_error (`Object [], Failure "invalid stream response"))
  in
  let history = [ input_entry allocator ] in
  (match
     selected_run
       ~env
       ~allocator
       ~history
       ~on_transcript_event:(Queue.enqueue observed)
       ~tools:(Some [])
       ~tool_tbl:(Hashtbl.create (module String))
       ~post_stream
       ()
   with
   | exception Res.Response_stream_parsing_error _ -> ()
   | _ -> failwith "expected original parsing failure");
  assert (
    not
      (Queue.exists observed ~f:(fun event ->
         match Transcript.Stream.view event with
         | Item_finalized _ -> true
         | _ -> false)));
  print_s
    [%sexp (!attempts : int), (History_entry.Allocator.next_sequence allocator : int)];
  [%expect {| (1 1) |}]
;;

let%expect_test "stream callbacks publish before the response tail is requested" =
  Eio_main.run
  @@ fun env ->
  let allocator =
    History_entry.Allocator.create ~namespace:"live-stream" ~next_sequence:0
    |> Result.ok_or_failwith
  in
  let observed = ref 0 in
  let events = stream_message ~output_index:0 ~item_id:"live-message" "live" in
  let first = List.hd_exn events in
  let rest = List.tl_exn events in
  let post_stream ~sw:_ ~inputs:_ =
    let first_pending = ref true in
    let rec stream () =
      if !first_pending
      then (
        first_pending := false;
        Seq.Cons (first, stream))
      else (
        assert (!observed > 0);
        Stdlib.List.to_seq rest ())
    in
    stream
  in
  let history =
    selected_run
      ~env
      ~allocator
      ~history:[ input_entry allocator ]
      ~on_transcript_event:(fun event ->
        match Transcript.Stream.view event with
        | Source_started _ | Source_finished _ -> ()
        | _ -> Int.incr observed)
      ~tools:(Some [])
      ~tool_tbl:(Hashtbl.create (module String))
      ~post_stream
      ()
  in
  print_s [%sexp (!observed : int), (List.map history ~f:entry_kind : string list)];
  [%expect {| (3 (input message)) |}]
;;

let%expect_test "parsing failure after publication propagates without replay" =
  Eio_main.run
  @@ fun env ->
  let allocator =
    History_entry.Allocator.create ~namespace:"published-failure" ~next_sequence:0
    |> Result.ok_or_failwith
  in
  let attempts = ref 0 in
  let observed = ref 0 in
  let post_stream ~sw:_ ~inputs:_ =
    Int.incr attempts;
    let first =
      List.hd_exn (stream_message ~output_index:0 ~item_id:"partial-message" "partial")
    in
    let emitted = ref false in
    fun () ->
      if not !emitted
      then (
        emitted := true;
        Seq.Cons
          ( first
          , fun () ->
              raise
                (Res.Response_stream_parsing_error
                   (`Object [], Failure "invalid streamed tail")) ))
      else Seq.Nil
  in
  (match
     selected_run
       ~env
       ~allocator
       ~history:[ input_entry allocator ]
       ~on_transcript_event:(fun event ->
         match Transcript.Stream.view event with
         | Source_started _ | Source_finished _ -> ()
         | _ -> Int.incr observed)
       ~tools:(Some [])
       ~tool_tbl:(Hashtbl.create (module String))
       ~post_stream
       ()
   with
   | exception Res.Response_stream_parsing_error _ -> ()
   | _ -> failwith "Expected streamed parsing failure");
  print_s [%sexp (!attempts : int), (!observed : int)];
  [%expect {| (1 1) |}]
;;

let%expect_test "conflicting completion payload fails before duplicate execution" =
  Eio_main.run
  @@ fun env ->
  let executions = ref 0 in
  let tool_tbl : (string, Ochat_function.runner) Hashtbl.t =
    Hashtbl.create (module String)
  in
  Hashtbl.set tool_tbl ~key:"echo" ~data:(fun ~invocation:_ payload ->
    Int.incr executions;
    Res.Tool_output.Output.Text payload);
  let added, first =
    stream_function_call
      ~output_index:0
      ~item_id:"conflict-1"
      ~call_id:"call-conflict"
      ~arguments:"one"
  in
  let _, second =
    stream_function_call
      ~output_index:0
      ~item_id:"conflict-1"
      ~call_id:"call-conflict"
      ~arguments:"two"
  in
  (try
     ignore
       (run_entry_stream
          env
          ~namespace:"tool-conflict"
          ~responses:[ [ added; first; second ] ]
          ~tool_tbl
          ()
        : History_entry.Allocator.t * History_entry.t list);
     print_endline "unexpected success"
   with
   | Inference_runtime.Contract_violation Conflicting_candidate ->
     print_endline "conflicting finalized candidate rejected");
  [%test_eq: int] 1 !executions;
  [%expect {| conflicting finalized candidate rejected |}]
;;

let%expect_test "file-backed stream exposes final canonical message identity" =
  let temp_dir = "ochat-stream-identity-" ^ Int.to_string (Random.int 1_000_000) in
  Core_unix.mkdir_p temp_dir;
  let output_file = Filename.concat temp_dir "conversation.chatmd" in
  Out_channel.write_all output_file ~data:"<user>hello</user>\n";
  Eio_main.run
  @@ fun env ->
  let history_events = Queue.create () in
  let final_history = ref None in
  let post_stream ~sw:_ ~inputs:_ =
    let events = stream_message ~output_index:0 ~item_id:"file-message" "done" in
    let first = List.hd_exn events in
    let rest = List.tl_exn events in
    let first_pending = ref true in
    let rec stream () =
      if !first_pending
      then (
        first_pending := false;
        Seq.Cons (first, stream))
      else (
        assert (not (Queue.is_empty history_events));
        Stdlib.List.to_seq rest ())
    in
    stream
  in
  let fixture =
    Inference_fixture.create
      ~namespace:"file-stream"
      ~default_model:"fixture"
      ~post_stream
  in
  let ctx =
    Inference_fixture.ctx
      fixture
      ~env
      ~dir:(Eio.Stdenv.cwd env)
      ~tool_dir:(Eio.Stdenv.cwd env)
      ~cache:(Chat_response.Cache.create ~max_size:1 ())
      ()
  in
  Chat_response.Driver.run_completion_stream
    ~env
    ~output_file
    ~inference_context:ctx.inference_context
    ~inference_identity:ctx.inference_identity
    ~on_inference_attempt:ignore
    ~on_inference_completion:ignore
    ~on_transcript_event:(Queue.enqueue history_events)
    ~on_final_history:(fun history -> final_history := Some history)
    ();
  let history = Option.value_exn !final_history in
  let message =
    List.find_exn history ~f:(fun entry -> String.equal (entry_kind entry) "message")
  in
  let message_id = History_entry.id message in
  let finalized =
    Queue.to_list history_events
    |> List.filter_map ~f:(fun event ->
      match Transcript.Stream.view event with
      | Item_finalized { entry; _ } -> Some entry
      | _ -> None)
  in
  print_s
    [%sexp
      (List.length finalized : int)
    , (List.for_all finalized ~f:(fun entry ->
         History_entry.Id.equal (History_entry.id entry) message_id)
       : bool)
    , (List.map history ~f:entry_kind : string list)];
  [%expect {| (1 true (input message)) |}]
;;

module Redaction_probe = struct
  type t =
    { direct : Transcript.Stream.t Queue.t
    ; sourced : Transcript.Stream.t Queue.t
    ; correlated : Transcript.Stream.t Queue.t
    ; executed : string Queue.t
    }

  let secret = "unit-secret-boundary"
  let payload = {|{"text":"unit-secret-boundary"}|}
  let safe_payload = {|{"text":"<redacted>"}|}

  let redact ~name:_ value =
    String.substr_replace_all value ~pattern:secret ~with_:"<redacted>"
  ;;

  let create () =
    { direct = Queue.create ()
    ; sourced = Queue.create ()
    ; correlated = Queue.create ()
    ; executed = Queue.create ()
    }
  ;;

  let event_payload event =
    match Transcript.Stream.view event with
    | Item_announced { header = Some (Transcript.Header.Call _); _ } -> Some ""
    | Changed { target = Call_input _; change = Append text | Replace text; _ } ->
      Some text
    | Item_finalized { entry; _ } ->
      (match
         History_entry.Payload.Semantic.view
           (History_entry.Payload.semantic (History_entry.payload entry))
       with
       | Call { input_bytes; _ } -> Some input_bytes
       | _ -> None)
    | _ -> None
  ;;

  let payloads events = Queue.to_list events |> List.filter_map ~f:event_payload
  let observers t = [ t.direct; t.sourced; t.correlated ]

  let with_directory env f =
    let name = sprintf "redaction-unit-%08x" (Random.int 0x3fffffff) in
    let directory = Eio.Path.(Eio.Stdenv.cwd env / name) in
    Eio.Path.mkdir ~perm:0o700 directory;
    Exn.protect
      ~f:(fun () -> f directory)
      ~finally:(fun () -> Eio.Path.rmtree ~missing_ok:true directory)
  ;;

  let tool_table t =
    let table = String.Table.create () in
    Hashtbl.set table ~key:"echo" ~data:(fun ~invocation:_ input ->
      Queue.enqueue t.executed input;
      Res.Tool_output.Output.Text "executed");
    table
  ;;

  let run t env directory post_stream =
    let allocator =
      History_entry.Allocator.create ~namespace:"redaction-unit" ~next_sequence:0
      |> Result.ok_or_failwith
    in
    selected_run
      ~env
      ~datadir:directory
      ~allocator
      ~history:[ input_entry allocator ]
      ~tools:(Some [])
      ~tool_tbl:(tool_table t)
      ~parallel_tool_calls:false
      ~redact_tool_payload:redact
      ~post_stream
      ~on_transcript_event:(fun event ->
        List.iter (observers t) ~f:(fun observer -> Queue.enqueue observer event))
      ()
  ;;

  let partial_added added prefix =
    match added with
    | Res.Response_stream.Output_item_added event ->
      let item =
        match event.item with
        | Function_call call ->
          Res.Response_stream.Item.Function_call { call with arguments = prefix }
        | Custom_function call -> Custom_function { call with input = prefix }
        | _ -> assert false
      in
      Res.Response_stream.Output_item_added { event with item }
    | _ -> assert false
  ;;

  let delta kind text =
    match kind with
    | `Function ->
      Res.Response_stream.Function_call_arguments_delta
        { item_id = "redaction-item"
        ; output_index = 0
        ; delta = text
        ; type_ = "response.function_call_arguments.delta"
        }
    | `Custom ->
      Res.Response_stream.Custom_tool_call_input_delta
        { item_id = "redaction-item"
        ; output_index = 0
        ; delta = text
        ; type_ = "response.custom_tool_call_input.delta"
        }
  ;;

  let events kind =
    let added, done_ =
      match kind with
      | `Function ->
        stream_function_call
          ~output_index:0
          ~item_id:"redaction-item"
          ~call_id:"redaction-call"
          ~arguments:payload
      | `Custom ->
        stream_custom_call
          ~output_index:0
          ~item_id:"redaction-item"
          ~call_id:"redaction-call"
          ~input:payload
    in
    let prefix_length = String.substr_index_exn payload ~pattern:secret + 5 in
    let added = partial_added added (String.prefix payload prefix_length) in
    let chunks =
      String.drop_prefix payload prefix_length
      |> String.to_list
      |> List.map ~f:(fun ch -> delta kind (String.of_char ch))
    in
    added :: chunks, done_
  ;;

  let require_withheld t =
    List.iter (observers t) ~f:(fun events ->
      assert (List.for_all (payloads events) ~f:String.is_empty))
  ;;

  let provider t kind ~abort =
    let fragments, done_ = events kind in
    let first = ref true in
    fun ~sw:_ ~inputs:_ ->
      if not !first
      then
        Stdlib.List.to_seq
          (stream_message ~output_index:0 ~item_id:"redaction-message" "done")
      else (
        first := false;
        let tail () =
          require_withheld t;
          if abort then failwith "redaction-probe-aborted";
          Seq.Cons (done_, Seq.empty)
        in
        Seq.append (Stdlib.List.to_seq fragments) tail)
  ;;

  let check_completed t history =
    let expected = [ ""; safe_payload ] in
    assert (List.equal String.equal (Queue.to_list t.executed) [ payload ]);
    List.iter (observers t) ~f:(fun events ->
      assert (List.equal String.equal (payloads events) expected));
    List.iter history ~f:(fun entry ->
      match Openai.Responses_history.item_exn entry with
      | Res.Item.Function_call call -> assert (String.equal call.arguments safe_payload)
      | Custom_tool_call call -> assert (String.equal call.input safe_payload)
      | _ -> ())
  ;;

  let complete env directory kind =
    let t = create () in
    let history = run t env directory (provider t kind ~abort:false) in
    check_completed t history
  ;;

  let abort env directory kind =
    let t = create () in
    (match run t env directory (provider t kind ~abort:true) with
     | exception Failure message when String.equal message "redaction-probe-aborted" -> ()
     | _ -> failwith "expected provider abort");
    require_withheld t;
    assert (Queue.is_empty t.executed)
  ;;
end

let%expect_test
    "function/custom redaction withholds fragments and preserves executable input"
  =
  Eio_main.run (fun env ->
    Redaction_probe.with_directory env (fun directory ->
      List.iter [ `Function; `Custom ] ~f:(Redaction_probe.complete env directory)));
  print_s
    [%sexp
      "function/custom: completion-only, all observers redacted, raw execution preserved"];
  [%expect
    {| "function/custom: completion-only, all observers redacted, raw execution preserved" |}]
;;

let%expect_test "aborted function/custom argument streams publish no secret fragments" =
  Eio_main.run (fun env ->
    Redaction_probe.with_directory env (fun directory ->
      List.iter [ `Function; `Custom ] ~f:(Redaction_probe.abort env directory)));
  print_s [%sexp "function/custom: abort withheld arguments and did not execute"];
  [%expect {| "function/custom: abort withheld arguments and did not execute" |}]
;;

let%expect_test "tool observer adapters preserve exact typed host rejection" =
  let module P = Agent_protocol in
  Eio_main.run (fun env ->
    List.iter [ `Pre_tool; `Host_prepare; `Post_tool ] ~f:(fun mode ->
      Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 10. (fun () ->
        let namespace =
          match mode with
          | `Pre_tool -> "typed-pre-tool"
          | `Host_prepare -> "typed-host-prepare"
          | `Post_tool -> "typed-post-tool"
        in
        let allocator =
          History_entry.Allocator.create ~namespace ~next_sequence:0 |> ok_or_fail
        in
        let rejection =
          P.Error.create
            Permission_denied
            ~message:"selected tool observer rejection"
            ~retryable:false
            ~data:(`Object [ "retained", `Array [ `String namespace; `Number "537" ] ])
            ()
        in
        let rejected = ref 0 in
        let reject () =
          Int.incr rejected;
          raise (Chat_response.Ctx.Effect_rejected rejection)
        in
        let handlers : Stream.moderator_event_handlers =
          { before_model_call = (fun () -> Ok ())
          ; handle =
              (fun ~history:_ ~available_tools:_ ~now_ms:_ ~event ->
                match mode, event with
                | `Pre_tool, Moderation.Event.Pre_tool_call _
                | `Post_tool, Moderation.Event.Post_tool_response _ -> reject ()
                | _ -> Ok None)
          ; drain = (fun ~history:_ ~available_tools:_ ~now_ms:_ ~max_events:_ -> Ok [])
          }
        in
        let moderator = { (moderator ()) with event_handlers = Some handlers } in
        (* A dispatcher is required to exercise the pre-tool catch that normally
           converts unexpected host failures into a synthetic rejected call. *)
        let dispatch_tool : Stream.Tool_dispatch.t =
          { protection = None
          ; for_fork = None
          ; commit_call = (fun _ -> false)
          ; prepare_call =
              (match mode with
               | `Host_prepare -> Some (fun _ -> reject ())
               | `Pre_tool | `Post_tool -> None)
          ; validate_original = (fun ~kind:_ ~name:_ ~payload:_ -> Ok ())
          ; run = (fun ?run_native:_ _ ~authorize:_ -> None)
          }
        in
        let native_calls = ref 0 in
        let tool_tbl = String.Table.create () in
        Hashtbl.set tool_tbl ~key:"echo" ~data:(fun ~invocation:_ _ ->
          Int.incr native_calls;
          Res.Tool_output.Output.Text "native result");
        let added, done_ =
          stream_function_call
            ~output_index:0
            ~item_id:"typed-observer-item"
            ~call_id:"typed-observer-call"
            ~arguments:"null"
        in
        let requests = ref 0 in
        let committed = Queue.create () in
        let published_outputs = ref 0 in
        let result =
          try
            ignore
              (selected_run
                 ~env
                 ~allocator
                 ~history:[ input_entry allocator ]
                 ~tools:(Some [])
                 ~tool_tbl
                 ~moderator
                 ~dispatch_tool
                 ~parallel_tool_calls:false
                 ~on_history_item_appended:(Queue.enqueue committed)
                 ~on_history_tool_out:(fun _ -> Int.incr published_outputs)
                 ~post_stream:(fun ~sw:_ ~inputs:_ ->
                   Int.incr requests;
                   if !requests > 1 then failwith "unexpected tool observer retry";
                   [ added; done_ ] |> Stdlib.List.to_seq)
                 ()
               : History_entry.t list);
            Ok ()
          with
          | exn -> Error (exn, Stdlib.Printexc.get_raw_backtrace ())
        in
        (* All oracles run after every stream exception adapter has unwound. *)
        (match result with
         | Error (Chat_response.Ctx.Effect_rejected actual, _) ->
           assert (
             Jsonaf.exactly_equal (P.Error.to_json rejection) (P.Error.to_json actual))
         | Error (exn, backtrace) -> Exn.raise_with_original_backtrace exn backtrace
         | Ok () -> failwith "tool observer rejection did not escape");
        [%test_eq: int] 1 !rejected;
        [%test_eq: int] 1 !requests;
        let expected_native, expected_entries =
          match mode with
          | `Pre_tool | `Host_prepare -> 0, []
          | `Post_tool -> 1, [ "function-call"; "function-output" ]
        in
        [%test_eq: int] expected_native !native_calls;
        [%test_eq: int] expected_native !published_outputs;
        [%test_eq: string list]
          expected_entries
          (Queue.to_list committed |> List.map ~f:entry_kind))));
  print_endline
    "pre-tool/host-prepare/post-tool preserve whole host errors; no retry; post-tool \
     rejection retains the committed native result";
  [%expect
    {| pre-tool/host-prepare/post-tool preserve whole host errors; no retry; post-tool rejection retains the committed native result |}]
;;
