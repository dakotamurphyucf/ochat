open! Core
module W = Agent_protocol.Instruction_control

type t =
  | Skill of W.Member.t
  | Project of W.Source_request.t

let member_identity (left : W.Member.t) (right : W.Member.t) =
  W.Root_id.equal left.root right.root
  && Source.Portable_path.equal left.member right.member
;;

let project_scope source =
  match W.Source_request.selection source with
  | Project { root; scope } -> Some (root, scope)
  | Skills _ -> None
;;

let same_project_scope left right =
  match project_scope left, project_scope right with
  | Some (left_root, left_scope), Some (right_root, right_scope) ->
    W.Root_id.equal left_root right_root
    && Option.equal Source.Portable_path.equal left_scope right_scope
  | _ -> false
;;

let same_source left right =
  let same_selection =
    match W.Source_request.selection left, W.Source_request.selection right with
    | Project _, Project _ -> same_project_scope left right
    | Skills left, Skills right -> List.equal W.Root_id.equal left right
    | Project _, Skills _ | Skills _, Project _ -> false
  in
  same_selection
  && List.equal
       W.Member.equal
       (W.Source_request.members left)
       (W.Source_request.members right)
;;

let same_identity left right =
  match left, right with
  | Skill left, Skill right -> member_identity left right
  | Project left, Project right -> same_project_scope left right
  | Skill _, Project _ | Project _, Skill _ -> false
;;

let members = function
  | Skill member -> [ member ]
  | Project source -> W.Source_request.members source
;;

let equal left right =
  same_identity left right && List.equal W.Member.equal (members left) (members right)
;;

let selected (inspected : W.View.t) =
  Option.to_list (Option.map inspected.project ~f:(fun source -> Project source))
  @ List.map inspected.skills ~f:(fun member -> Skill member)
;;

let skills members =
  let roots =
    List.map members ~f:(fun (member : W.Member.t) -> member.root)
    |> List.fold ~init:[] ~f:(fun roots root ->
      if List.mem roots root ~equal:W.Root_id.equal then roots else root :: roots)
    |> List.rev
  in
  W.Source_request.create ~selection:(W.Selection.Skills roots) ~members
;;

let source = function
  | Skill member -> skills [ member ]
  | Project source -> Ok source
;;

let activation package (inspected : W.View.t) =
  match package with
  | Project source -> Ok source
  | Skill member ->
    let present = List.exists inspected.skills ~f:(member_identity member) in
    let selected =
      if present
      then
        List.map inspected.skills ~f:(fun existing ->
          if member_identity member existing then member else existing)
      else inspected.skills @ [ member ]
    in
    skills selected
;;

let removal = function
  | Project _ -> W.Request.Remove.Project
  | Skill member -> W.Request.Remove.Skills [ member ]
;;

let name = function
  | Project _ -> "Project guidance"
  | Skill member ->
    (match
       List.rev (String.split (Source.Portable_path.to_string member.member) ~on:'/')
     with
     | "SKILL.md" :: slug :: _ ->
       let words = String.tr ~target:'-' ~replacement:' ' slug in
       String.capitalize words
     | _ -> Source.Portable_path.to_string member.member)
;;

let key = function
  | Skill member ->
    String.concat
      ~sep:"/"
      [ "skill"
      ; W.Root_id.to_string member.root
      ; Source.Portable_path.to_string member.member
      ]
  | Project source ->
    (match project_scope source with
     | Some (root, scope) ->
       String.concat
         ~sep:"/"
         [ "project"
         ; W.Root_id.to_string root
         ; Option.value_map scope ~default:"" ~f:Source.Portable_path.to_string
         ]
     | None -> "project")
;;
