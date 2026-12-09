open Check_env

let missing_signal_warnings ~sm all_signals covered (st : Ast.def_state) =
  let missing = SSet.diff all_signals covered in
  SSet.elements missing
  |> List.map (fun sig_name ->
      warning ~scope:sm st.name.loc
        (Fmt.str "signal '%s' not handled in state '%s'" sig_name st.name.data))

let signals trs =
  List.fold_left
    (fun acc (_, (tr : Ast.spec_state_transition)) ->
      SSet.add tr.signal.data acc)
    SSet.empty trs

let signal_coverage ~sm env =
  let all_signals =
    SMap.fold (fun name _ acc -> SSet.add name acc) env.signals SSet.empty
  in
  if SSet.is_empty all_signals then []
  else
    List.concat_map
      (fun (q, (st : Ast.def_state Ast.node)) ->
        let covered = signals (transitions env.names q) in
        missing_signal_warnings ~sm all_signals covered st.data)
      (leaves env.names)

(* The transition graph of the leaf states, by qualified name, and the
   location of each state. A state has an edge for each of its transitions and
   of those that it inherits, to each leaf state that the transition can
   enter. *)
let build_state_graph names =
  List.fold_left
    (fun (graph, locs) (q, (st : Ast.def_state Ast.node)) ->
      let next =
        List.fold_left
          (fun acc (scope, (tr : Ast.spec_state_transition)) ->
            match tr.action with
            | Ast.Transition te ->
                List.fold_left
                  (fun acc -> function
                    | _, Some (q, State _) -> SSet.add q acc | _ -> acc)
                  acc
                  (reach ~enter:true names ~scope te.data.target)
            | Ast.Do _ -> acc)
          SSet.empty (transitions names q)
      in
      (SMap.add q next graph, SMap.add q st.data.name.loc locs))
    (SMap.empty, SMap.empty) (leaves names)

let reverse_graph graph =
  SMap.fold
    (fun src succs acc ->
      SSet.fold
        (fun dst acc ->
          let prev =
            match SMap.find_opt dst acc with Some s -> s | None -> SSet.empty
          in
          SMap.add dst (SSet.add src prev) acc)
        succs acc)
    graph SMap.empty

(* The nodes that reach one of [seeds] in the graph whose reverse is
   [rev_graph]. *)
let backward_reachable rev_graph seeds =
  let visited = Hashtbl.create 16 in
  let queue = Queue.create () in
  SSet.iter
    (fun t ->
      Hashtbl.replace visited t true;
      Queue.push t queue)
    seeds;
  while not (Queue.is_empty queue) do
    let node = Queue.pop queue in
    let preds =
      match SMap.find_opt node rev_graph with Some s -> s | None -> SSet.empty
    in
    SSet.iter
      (fun p ->
        if not (Hashtbl.mem visited p) then (
          Hashtbl.replace visited p true;
          Queue.push p queue))
      preds
  done;
  visited

(* The states of a cycle from which no path reaches a state without
   transitions. *)
let liveness ~sm env =
  let graph, locs = build_state_graph env.names in
  if SMap.cardinal graph <= 1 then []
  else
    let terminals =
      SMap.fold
        (fun name succs acc ->
          if SSet.is_empty succs then SSet.add name acc else acc)
        graph SSet.empty
    in
    let can_terminate = backward_reachable (reverse_graph graph) terminals in
    let succs v = SSet.elements (SMap.find v graph) in
    let roots = List.map fst (SMap.bindings graph) in
    List.filter_map
      (fun component ->
        match List.sort String.compare component with
        | _ :: _ :: _ as states
          when not (List.exists (Hashtbl.mem can_terminate) states) ->
            Some
              (warningf ~scope:sm
                 (SMap.find (List.hd states) locs)
                 "states {%s} form a cycle with no exit"
                 (String.concat ", " (List.map (Fmt.str "'%s'") states)))
        | _ -> None)
      (cycles ~succs roots).components

(* The names of each namespace that are referenced. *)
type used = {
  actions : (string, bool) Hashtbl.t;
  guards : (string, bool) Hashtbl.t;
  signals : (string, bool) Hashtbl.t;
}

let mark tbl (id : Ast.ident Ast.node) = Hashtbl.replace tbl id.data true

let collect_used_names names =
  let used =
    {
      actions = Hashtbl.create 16;
      guards = Hashtbl.create 16;
      signals = Hashtbl.create 16;
    }
  in
  List.iter
    (function
      | _, Check_env.Action a -> mark used.actions a
      | _, Guard g -> mark used.guards g
      | _, Signal s -> mark used.signals s
      | _, Target _ -> ())
    (uses names);
  used

let unused_declarations ~sm (env : env) =
  let used = collect_used_names env.names in
  let check_unused kind used declared =
    SMap.fold
      (fun name loc acc ->
        if Hashtbl.mem used name then acc
        else warning ~scope:sm loc (Fmt.str "unused %s '%s'" kind name) :: acc)
      declared []
  in
  check_unused "action" used.actions env.actions
  @ check_unused "guard" used.guards env.guards
  @ check_unused "signal" used.signals env.signals

(* The states that handle a signal that an ancestor handles. *)
let transition_shadowing ~sm env =
  List.concat_map
    (function
      | q, State (st : Ast.def_state Ast.node) ->
          let own =
            signals
              (List.filter (fun (o, _) -> o = q) (transitions env.names q))
          in
          let above = signals (transitions env.names (scope_of q)) in
          SSet.fold
            (fun sig_name acc ->
              warning ~scope:sm st.data.name.loc
                (Fmt.str "state '%s' shadows parent handler for signal '%s'"
                   st.data.name.data sig_name)
              :: acc)
            (SSet.inter own above) []
      | _, Choice _ -> [])
    (nodes env.names)

(* The leaf states that neither they nor their ancestors give a transition,
   in a state machine with signals: they react to no signal. *)
let deadlock_states ~sm (env : env) =
  if SMap.is_empty env.signals then []
  else
    List.filter_map
      (fun (q, (st : Ast.def_state Ast.node)) ->
        if transitions env.names q <> [] then None
        else
          Some
            (warning ~scope:sm st.data.name.loc
               (Fmt.str
                  "state '%s' has no outgoing transitions (potential deadlock)"
                  st.data.name.data)))
      (leaves env.names)
