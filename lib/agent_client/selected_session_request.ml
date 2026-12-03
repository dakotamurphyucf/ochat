module P = Agent_protocol

type pending_target =
  { expected_generation : int
  ; expected_pending_revision : P.Pending_input.Revision.t
  ; history_id : P.History.Id.t
  ; expected_content_revision : P.History.Content_revision.t
  }

type _ read =
  | Pending_inputs : P.Page.Request.t -> P.Pending_query.View.t read
  | Pending_input : P.History.Id.t -> P.Pending_query.Outcome.t read
  | Configuration : P.Session_configuration.t read
  | Prompt_upgrade_target : P.Id.Prompt_definition.t -> P.Prompt.t read
  | Configuration_options :
      { generation : int
      ; revision : int64
      }
      -> P.Session_configuration_options.t read

type _ write =
  | Start : { queue_if_limited : bool } -> P.Session.t write
  | Stop_gracefully : { generation : int } -> P.Session.t write
  | Cancel_operation :
      { generation : int
      ; operation_id : P.Id.Operation.t
      }
      -> P.Session.t write
  | Send :
      P.Pending_input.Timing.t * P.Session.Message_content.t
      -> P.Method_result.Send_message.t write
  | Cancel_pending : pending_target -> P.Pending_control.Result.t write
  | Replace_pending : pending_target * string -> P.Pending_control.Result.t write
  | Edit_history :
      { generation : int
      ; revision : int64
      ; edit : P.History_edit.t
      }
      -> P.Method_result.History_edit.t write
  | Continue_history :
      { generation : int
      ; revision : int64
      }
      -> P.Method_result.History_continue.t write
  | Update_configuration :
      { generation : int
      ; revision : int64
      ; patch : P.Session_configuration.Patch.t
      }
      -> P.Session_configuration.t write
  | Upgrade_prompt :
      { generation : int
      ; revision : int64
      ; prompt_id : P.Id.Prompt_definition.t
      ; target_revision : P.Id.Prompt_revision.t
      ; allow_migration : bool
      }
      -> P.Session.t write
  | Update_metadata :
      { metadata_revision : int64
      ; patch : P.Session_metadata.Patch.t
      }
      -> P.Session.t write
  | Update_organization :
      { metadata_revision : int64
      ; patch : P.Session_organization.Patch.t
      }
      -> P.Session.t write
  | Respond_permission :
      { id : P.Id.Permission.t
      ; generation : int
      ; choice : P.Permission.choice
      ; reason : string option
      }
      -> P.Permission.t write
  | Start_run :
      { generation : int
      ; revision : int64
      ; mode : P.Run.Mode.t
      ; input : P.Run_start.Input.t
      }
      -> P.Run_receipt.t write
