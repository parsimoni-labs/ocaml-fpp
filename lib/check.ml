(** State machine static analysis.

    Orchestrates core error checks ({!Check_core}) and optional warning-level
    analyses ({!Check_warn}) over FPP state machines. *)

(* ── Analysis categories ────────────────────────────────────────────── *)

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

let analyses =
  [
    "coverage";
    "liveness";
    "unused";
    "shadowing";
    "deadlock";
    "unconnected";
    "sync_cycle";
  ]

(* ── Error helpers ──────────────────────────────────────────────────── *)

let err_unknown_analysis name = Fmt.error "unknown analysis '%s'" name

(* ── Severity levels ──────────────────────────────────────────────── *)

type level = Check_env.level = Off | Warning | Error

(* ── Warning and error specs ──────────────────────────────────────── *)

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

(* ── Configuration ──────────────────────────────────────────────────── *)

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

(* ── Re-exported types ──────────────────────────────────────────────── *)

type diagnostic = Check_env.diagnostic = {
  severity : [ `Error | `Warning ];
  loc : Ast.loc;
  sm_name : string;
  msg : string;
}

let pp_diagnostic = Check_env.pp_diagnostic

(* ── Entry points ───────────────────────────────────────────────────── *)

let run_analysis config analysis f =
  Check_env.run_analysis (level_of config analysis) f

(* The errors about the whole of [sm] are at [loc]. *)
let state_machine_in ~tu_env ~scope ~loc config (sm : Ast.def_state_machine) =
  let sm_name = sm.name.data in
  match sm.members with
  | None -> []
  | Some members ->
      let env = Check_env.build_sm_env ~scope members in
      let core = Check_core.run ~sm_name ~sm_loc:loc ~tu_env env members in
      let coverage =
        run_analysis config Coverage (fun () ->
            Check_warn.signal_coverage ~sm_name env members)
      in
      let live =
        run_analysis config Liveness (fun () ->
            Check_warn.liveness ~sm_name members)
      in
      let unused =
        run_analysis config Unused (fun () ->
            Check_warn.unused_declarations ~sm_name env members)
      in
      let shadow =
        run_analysis config Shadowing (fun () ->
            Check_warn.transition_shadowing ~sm_name members)
      in
      let dead =
        run_analysis config Deadlock (fun () ->
            Check_warn.deadlock_states ~sm_name env members)
      in
      core @ coverage @ live @ unused @ shadow @ dead

(** The type defined by a module or component member, if any, and the type it
    aliases. *)
let type_def : Ast.module_member -> _ = function
  | Ast.Def_alias_type { name = n; type_; _ } -> Some (n, Some type_)
  | Ast.Def_abs_type { name = n; _ }
  | Ast.Def_array { name = n; _ }
  | Ast.Def_enum { name = n; _ }
  | Ast.Def_struct { name = n; _ } ->
      Some (n, None)
  | _ -> None

let comp_type_def : Ast.component_member -> _ = function
  | Ast.Def_alias_type { name = n; type_; _ } -> Some (n, Some type_)
  | Ast.Def_abs_type { name = n; _ }
  | Ast.Def_array { name = n; _ }
  | Ast.Def_enum { name = n; _ }
  | Ast.Def_struct { name = n; _ } ->
      Some (n, None)
  | _ -> None

let add_types def scope members =
  List.fold_left
    (fun scope (_, n, _) ->
      match def n.Ast.data with
      | Some (n, alias) -> Check_env.add_type ?alias n scope
      | None -> scope)
    scope members

(** State machines of modules and components, with the translation unit scope
    [tu_env] inside them and the types of their enclosing scopes. *)
let rec collect_state_machines tu_env scope members =
  let scope = add_types type_def scope members in
  let inside tu_env scope loc (sm : Ast.def_state_machine) =
    (Check_tu_env.enter_module tu_env sm.name.data, scope, loc, sm)
  in
  List.concat_map
    (fun (_, n, _) ->
      match n.Ast.data with
      | Ast.Def_state_machine sm -> [ inside tu_env scope n.Ast.loc sm ]
      | Ast.Def_module m ->
          let tu_env = Check_tu_env.enter_module tu_env m.name.data in
          collect_state_machines tu_env scope m.Ast.members
      | Ast.Def_component c ->
          let scope = add_types comp_type_def scope c.members in
          let tu_env = Check_tu_env.enter_module tu_env c.name.data in
          List.filter_map
            (fun (_, (n : Ast.component_member Ast.node), _) ->
              match n.Ast.data with
              | Ast.Def_state_machine sm -> Some (inside tu_env scope n.loc sm)
              | _ -> None)
            c.members
      | _ -> [])
    members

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
   its enclosing scopes. *)
let state_machines ~keep config tu_env (tu : Ast.translation_unit) =
  collect_state_machines tu_env Check_env.empty_env tu.tu_members
  |> List.concat_map (fun (tu_env, scope, loc, (sm : Ast.def_state_machine)) ->
      if keep sm then state_machine_in ~tu_env ~scope ~loc config sm else [])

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
    Check_implied.run ~scope:"<tu>" tu_env ~type_args tu.Ast.tu_members
  in
  let tu_diags =
    Check_tu.run ~unconnected:config.unconnected ~sync_cycle:config.sync_cycle
      tu_env tu.Ast.tu_members
  in
  let sm_diags = state_machines ~keep:(fun _ -> true) config tu_env tu in
  expansions @ argument_errors tu_env arguments @ implied @ tu_diags @ sm_diags
