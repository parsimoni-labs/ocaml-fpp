type analysis =
  | Coverage
  | Liveness
  | Unused
  | Shadowing
  | Deadlock
  | Unconnected
  | Sync_cycle

let all_analyses =
  [ Coverage; Liveness; Unused; Shadowing; Deadlock; Unconnected; Sync_cycle ]

let string_of_analysis = function
  | Coverage -> "coverage"
  | Liveness -> "liveness"
  | Unused -> "unused"
  | Shadowing -> "shadowing"
  | Deadlock -> "deadlock"
  | Unconnected -> "unconnected"
  | Sync_cycle -> "sync_cycle"

let analysis_of_string = function
  | "coverage" | "cov" -> Some Coverage
  | "liveness" | "liv" -> Some Liveness
  | "unused" | "unu" -> Some Unused
  | "shadowing" | "sha" -> Some Shadowing
  | "deadlock" | "dea" -> Some Deadlock
  | "unconnected" | "unc" -> Some Unconnected
  | "sync_cycle" | "syn" -> Some Sync_cycle
  | _ -> None

let err_unknown_analysis name = Fmt.error "unknown analysis '%s'" name

type level = Check_env.level = Off | Warning | Error

type directive =
  | Enable of analysis
  | Disable of analysis
  | Enable_all
  | Disable_all

let parse_one s =
  let s = String.trim s in
  if s = "" then Ok []
  else
    let sign, name =
      if String.length s > 0 && s.[0] = '+' then
        (`Enable, String.sub s 1 (String.length s - 1))
      else if String.length s > 0 && s.[0] = '-' then
        (`Disable, String.sub s 1 (String.length s - 1))
      else (`Enable, s)
    in
    let name = String.trim name in
    if name = "all" || name = "A" then
      match sign with
      | `Enable -> Ok [ Enable_all ]
      | `Disable -> Ok [ Disable_all ]
    else
      match analysis_of_string name with
      | Some a -> (
          match sign with
          | `Enable -> Ok [ Enable a ]
          | `Disable -> Ok [ Disable a ])
      | None -> err_unknown_analysis name

let parse_spec s =
  let parts = String.split_on_char ',' s in
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | p :: ps -> (
        match parse_one p with
        | Ok ds -> go (List.rev_append ds acc) ps
        | Error _ as e -> e)
  in
  go [] parts

type config = {
  coverage : level;
  liveness : level;
  unused : level;
  shadowing : level;
  deadlock : level;
  unconnected : level;
  sync_cycle : level;
}

let default =
  {
    coverage = Warning;
    liveness = Warning;
    unused = Warning;
    shadowing = Warning;
    deadlock = Warning;
    unconnected = Warning;
    sync_cycle = Warning;
  }

let set_level config analysis level =
  match analysis with
  | Coverage -> { config with coverage = level }
  | Liveness -> { config with liveness = level }
  | Unused -> { config with unused = level }
  | Shadowing -> { config with shadowing = level }
  | Deadlock -> { config with deadlock = level }
  | Unconnected -> { config with unconnected = level }
  | Sync_cycle -> { config with sync_cycle = level }

let level_of config = function
  | Coverage -> config.coverage
  | Liveness -> config.liveness
  | Unused -> config.unused
  | Shadowing -> config.shadowing
  | Deadlock -> config.deadlock
  | Unconnected -> config.unconnected
  | Sync_cycle -> config.sync_cycle

let apply_warning_spec config directives =
  List.fold_left
    (fun c d ->
      match d with
      | Enable a ->
          let cur = level_of c a in
          if cur = Off then set_level c a Warning else c
      | Disable a -> set_level c a Off
      | Enable_all ->
          List.fold_left
            (fun c a ->
              let cur = level_of c a in
              if cur = Off then set_level c a Warning else c)
            c all_analyses
      | Disable_all ->
          List.fold_left (fun c a -> set_level c a Off) c all_analyses)
    config directives

let apply_error_spec config directives =
  List.fold_left
    (fun c d ->
      match d with
      | Enable a ->
          let cur = level_of c a in
          if cur <> Off then set_level c a Error else c
      | Disable a ->
          let cur = level_of c a in
          if cur = Error then set_level c a Warning else c
      | Enable_all ->
          List.fold_left
            (fun c a ->
              let cur = level_of c a in
              if cur <> Off then set_level c a Error else c)
            c all_analyses
      | Disable_all ->
          List.fold_left
            (fun c a ->
              let cur = level_of c a in
              if cur = Error then set_level c a Warning else c)
            c all_analyses)
    config directives

let config ~warning_spec ~error_spec =
  let c = apply_warning_spec default warning_spec in
  apply_error_spec c error_spec

type scope = Check_env.scope

type diagnostic = Check_env.diagnostic = {
  severity : [ `Error | `Warning ];
  loc : Ast.loc;
  scope : scope;
  msg : string;
}

let state_machine_of = Check_env.state_machine_of
let pp_diagnostic = Check_env.pp_diagnostic

let run_analysis config analysis f =
  Check_env.run_analysis (level_of config analysis) f

(* The errors about the whole of [def], whose scope is [sm], are at [loc]. *)
let state_machine_in ~sm ~tu_env ~loc config (def : Ast.def_state_machine) =
  match def.members with
  | None -> []
  | Some members ->
      let env = Check_env.build_sm_env members in
      let core = Check_core.run ~sm ~sm_loc:loc ~tu_env env members in
      let coverage =
        run_analysis config Coverage (fun () ->
            Check_warn.signal_coverage ~sm env members)
      in
      let live =
        run_analysis config Liveness (fun () -> Check_warn.liveness ~sm members)
      in
      let unused =
        run_analysis config Unused (fun () ->
            Check_warn.unused_declarations ~sm env members)
      in
      let shadow =
        run_analysis config Shadowing (fun () ->
            Check_warn.transition_shadowing ~sm members)
      in
      let dead =
        run_analysis config Deadlock (fun () ->
            Check_warn.deadlock_states ~sm env members)
      in
      core @ coverage @ live @ unused @ shadow @ dead

(* Each constant argument converts to the type of its parameter, and each
   instance argument implements the interface of its parameter. *)
let argument_errors tu_env arguments =
  let ctx = Topology.ctx tu_env in
  List.concat_map
    (function
      | Expand.Constant { scope; name; type_; value } ->
          let env, def =
            match type_.data with
            | Qual q -> (
                match Check_tu_env.find tu_env (fun e -> e.types) q.data with
                | Some found -> found
                | None -> (tu_env, Alias_def type_))
            | _ -> (tu_env, Alias_def type_)
          in
          Check_tu_env.check_default ~scope env def value
          |> List.map (fun (d : diagnostic) ->
              {
                d with
                msg =
                  Fmt.str "invalid argument for template parameter '%s': %s"
                    name d.msg;
              })
      | Expand.Instance { scope; name; interface; instance } ->
          Check_topo.check_instance_arg ctx tu_env ~scope ~name ~interface
            instance
      | Expand.Type _ -> [])
    arguments

(* [tu] expanded, with its modules merged, and its environment. *)
let model tu =
  let tu, expansions, arguments = Expand.run tu in
  let tu = { Ast.tu_members = Check_tu_env.merge_modules tu.tu_members } in
  (tu, expansions, arguments, Check_tu_env.build_tu_env tu.Ast.tu_members)

(* The diagnostics of the state machines of [tu] that [keep] selects, each in
   its scope. *)
let state_machines ~keep config tu_env (tu : Ast.translation_unit) =
  Check_tu_env.in_scopes
    (fun ~scope tu_env (n : Ast.module_member Ast.node) ->
      match n.data with
      | Ast.Def_state_machine def when keep def ->
          let sm = scope @ [ (`State_machine, def.name.data) ] in
          let tu_env = Check_tu_env.enter_module tu_env def.name.data in
          state_machine_in ~sm ~tu_env ~loc:n.loc config def
      | _ -> [])
    ~scope:[] tu_env tu.tu_members

let state_machine config tu name =
  let tu, _, _, tu_env = model tu in
  state_machines
    ~keep:(fun (sm : Ast.def_state_machine) -> sm.name.data = name)
    config tu_env tu

let unconnected tu =
  let tu, _, _, tu_env = model tu in
  Check_topo.unconnected tu_env tu.tu_members

let run config (tu : Ast.translation_unit) =
  let tu, expansions, arguments, tu_env = model tu in
  let type_args =
    List.filter_map
      (function
        | Expand.Type t -> Some t
        | Expand.Constant _ | Expand.Instance _ -> None)
      arguments
  in
  let implied =
    Check_implied.run ~scope:[] tu_env ~type_args tu.Ast.tu_members
  in
  let tu_diags =
    Check_tu.run ~unconnected:config.unconnected ~sync_cycle:config.sync_cycle
      tu_env tu.Ast.tu_members
  in
  let sm_diags = state_machines ~keep:(fun _ -> true) config tu_env tu in
  expansions @ argument_errors tu_env arguments @ implied @ tu_diags @ sm_diags
