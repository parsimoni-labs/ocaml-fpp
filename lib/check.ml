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
  | Completeness
  | Unconnected
  | Sync_cycle

let all_analyses =
  [
    Coverage;
    Liveness;
    Unused;
    Shadowing;
    Deadlock;
    Completeness;
    Unconnected;
    Sync_cycle;
  ]

let string_of_analysis = function
  | Coverage -> "coverage"
  | Liveness -> "liveness"
  | Unused -> "unused"
  | Shadowing -> "shadowing"
  | Deadlock -> "deadlock"
  | Completeness -> "completeness"
  | Unconnected -> "unconnected"
  | Sync_cycle -> "sync_cycle"

let analysis_of_string = function
  | "coverage" | "cov" -> Some Coverage
  | "liveness" | "liv" -> Some Liveness
  | "unused" | "unu" -> Some Unused
  | "shadowing" | "sha" -> Some Shadowing
  | "deadlock" | "dea" -> Some Deadlock
  | "completeness" | "com" -> Some Completeness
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
    "completeness";
    "unconnected";
    "sync_cycle";
  ]

(* ── Error helpers ──────────────────────────────────────────────────── *)

let err_unknown_analysis name = Error (Fmt.str "unknown analysis '%s'" name)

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
  completeness : level;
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
    completeness = Warning;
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
  | Completeness -> { config with completeness = level }
  | Unconnected -> { config with unconnected = level }
  | Sync_cycle -> { config with sync_cycle = level }

let level_of config = function
  | Coverage -> config.coverage
  | Liveness -> config.liveness
  | Unused -> config.unused
  | Shadowing -> config.shadowing
  | Deadlock -> config.deadlock
  | Completeness -> config.completeness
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

let state_machine_in ~types config (sm : Ast.def_state_machine) =
  let sm_name = sm.sm_name.data in
  match sm.sm_members with
  | None -> []
  | Some members ->
      let env = Check_env.build_sm_env members in
      let types = Check_env.SMap.union (fun _ _ t -> Some t) types env.types in
      let env = { env with types } in
      let core = Check_core.run ~sm_name ~sm_loc:sm.sm_name.loc env members in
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
      let complete =
        run_analysis config Completeness (fun () ->
            Check_warn.guard_completeness ~sm_name members)
      in
      core @ coverage @ live @ unused @ shadow @ dead @ complete

let state_machine = state_machine_in ~types:Check_env.SMap.empty

(** The type defined by a module or component member, if any. *)
let type_def = function
  | Ast.Mod_def_abs_type { abs_name = n; _ }
  | Ast.Mod_def_alias_type { alias_name = n; _ }
  | Ast.Mod_def_array { array_name = n; _ }
  | Ast.Mod_def_enum { enum_name = n; _ }
  | Ast.Mod_def_struct { struct_name = n; _ } ->
      Some n
  | _ -> None

let comp_type_def = function
  | Ast.Comp_def_abs_type { abs_name = n; _ }
  | Ast.Comp_def_alias_type { alias_name = n; _ }
  | Ast.Comp_def_array { array_name = n; _ }
  | Ast.Comp_def_enum { enum_name = n; _ }
  | Ast.Comp_def_struct { struct_name = n; _ } ->
      Some n
  | _ -> None

let add_types def types members =
  List.fold_left
    (fun types (_, n, _) ->
      match def n.Ast.data with
      | Some (n : Ast.ident Ast.node) -> Check_env.SMap.add n.data n.loc types
      | None -> types)
    types members

(** State machines of modules and components, with the types in their scope. *)
let rec collect_state_machines types members =
  let types = add_types type_def types members in
  List.concat_map
    (fun (_, n, _) ->
      match n.Ast.data with
      | Ast.Mod_def_state_machine sm -> [ (types, sm) ]
      | Ast.Mod_def_module m ->
          collect_state_machines types m.Ast.module_members
      | Ast.Mod_def_component c ->
          let types = add_types comp_type_def types c.comp_members in
          List.filter_map
            (fun (_, n, _) ->
              match n.Ast.data with
              | Ast.Comp_def_state_machine sm -> Some (types, sm)
              | _ -> None)
            c.comp_members
      | _ -> [])
    members

let run config (tu : Ast.translation_unit) =
  let tu = { Ast.tu_members = Check_tu_env.merge_modules tu.tu_members } in
  let tu_diags =
    Check_tu.run ~unconnected:config.unconnected ~sync_cycle:config.sync_cycle
      tu.Ast.tu_members
  in
  let sms = collect_state_machines Check_env.SMap.empty tu.Ast.tu_members in
  let sm_diags =
    List.concat_map (fun (types, sm) -> state_machine_in ~types config sm) sms
  in
  tu_diags @ sm_diags
