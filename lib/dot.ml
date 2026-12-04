(** State machine to Graphviz DOT rendering.

    Produces DOT digraphs from FPP state machine definitions. Graphviz DOT gives
    first-class edge labels, self-loop support, [subgraph cluster_*] containers,
    and HTML table labels for structured state annotations.

    Node IDs are quoted to preserve dot-separated paths (e.g. ["P.A"]). Edges
    are collected during node emission and emitted at the top level. *)

(* ── Helpers ──────────────────────────────────────────────────────── *)

module SSet = Set.Make (String)

let node_id prefix name = match prefix with "" -> name | p -> p ^ "." ^ name

let raw_target (qi : Ast.qual_ident Ast.node) =
  match qi.data with
  | Ast.Unqualified id -> id.data
  | Ast.Qualified _ -> Ast.string_of_qual_ident qi.data

let collect_ids members =
  let ids = ref SSet.empty in
  let rec from_state ~prefix (st : Ast.def_state) =
    let id = node_id prefix st.name.data in
    ids := SSet.add id !ids;
    List.iter
      (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state sub -> from_state ~prefix:id sub
        | Ast.Def_choice c -> ids := SSet.add (node_id id c.name.data) !ids
        | _ -> ())
      st.members
  in
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state st -> from_state ~prefix:"" st
      | Ast.Def_choice c -> ids := SSet.add c.name.data !ids
      | _ -> ())
    members;
  !ids

(* The composite states, by node id. *)
let collect_composites members =
  let rec from_state ~prefix acc (st : Ast.def_state) =
    let id = node_id prefix st.name.data in
    let acc =
      if Check_env.state_has_substates st then SSet.add id acc else acc
    in
    List.fold_left
      (fun acc (ann : Ast.state_member Ast.node Ast.annotated) ->
        match (Ast.unannotate ann).Ast.data with
        | Ast.Def_state sub -> from_state ~prefix:id acc sub
        | _ -> acc)
      acc st.members
  in
  List.fold_left
    (fun acc ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state st -> from_state ~prefix:"" acc st
      | _ -> acc)
    SSet.empty members

(* Graphviz has no edge to a cluster: an edge that names a composite state
   ends at the invisible node inside its cluster, clipped at the cluster's
   border by [lhead] or [ltail]. *)
let anchor id = id ^ ".__anchor__"

let resolve_target ids ~prefix (qi : Ast.qual_ident Ast.node) =
  let raw = raw_target qi in
  let local = node_id prefix raw in
  if SSet.mem local ids then local else raw

(* ── DOT string escaping ─────────────────────────────────────────── *)

let escape_dot s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string buf {|\"|}
      | '\\' -> Buffer.add_string buf {|\\|}
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let escape_html s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (fun c ->
      match c with
      | '&' -> Buffer.add_string buf "&amp;"
      | '<' -> Buffer.add_string buf "&lt;"
      | '>' -> Buffer.add_string buf "&gt;"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

(* ── Label formatting ─────────────────────────────────────────────── *)

let actions_of_transition (tr : Ast.spec_state_transition) =
  match tr.action with
  | Ast.Transition te ->
      List.map (fun (a : Ast.ident Ast.node) -> a.data) te.data.actions
  | Ast.Do acts -> List.map (fun (a : Ast.ident Ast.node) -> a.data) acts

let actions_of_trans_expr (te : Ast.transition_expr) =
  List.map (fun (a : Ast.ident Ast.node) -> a.data) te.actions

(** Build a unified HTML edge label. Components are omitted when empty. The
    signal is bold; all parts appear on a single line: [<b>x</b> [ y ] / z]. *)
let edge_label signal guard actions =
  let parts =
    (match signal with "" -> [] | s -> [ "<b>" ^ escape_html s ^ "</b>" ])
    @ (match guard with
      | None -> []
      | Some g -> [ "[ " ^ escape_html g ^ " ]" ])
    @
    match actions with
    | [] -> []
    | acts -> [ "/ " ^ String.concat ", " (List.map escape_html acts) ]
  in
  String.concat " " parts

(* ── Edge accumulator ─────────────────────────────────────────────── *)

type edge = { src : string; dst : string; label : string }

let edges : edge list ref = ref []
let add_edge src dst label = edges := { src; dst; label } :: !edges

(* ── DOT indentation ──────────────────────────────────────────────── *)

let indent ppf depth =
  for _ = 1 to depth do
    Fmt.pf ppf "  "
  done

(* ── Preamble ─────────────────────────────────────────────────────── *)

let pp_preamble ppf name =
  Fmt.pf ppf {|digraph "%s" {@.|} (escape_dot name);
  Fmt.pf ppf
    {|  compound=true;
  rankdir=TB;
  bgcolor=white;
  pad="0.4";
  node [fontname="Helvetica" fontsize=11];
  edge [fontname="Helvetica" fontsize=9 color="#5f6368" fontcolor="#1a1a2e"];
|}

(* ── Node emission ────────────────────────────────────────────────── *)

let emit_initial ppf ~ind id =
  indent ppf ind;
  Fmt.pf ppf
    {|"%s" [shape=circle width=0.25 fixedsize=true style=filled fillcolor="#1a1a2e" label=""];@.|}
    (escape_dot id)

let action_names members tag =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | m when tag m ->
          let acts =
            match m with
            | Ast.Entry acts | Ast.Exit acts ->
                List.map (fun (a : Ast.ident Ast.node) -> a.data) acts
            | _ -> []
          in
          Some acts
      | _ -> None)
    members
  |> List.concat

let state_annotations (st : Ast.def_state) =
  let entry =
    let acts =
      action_names st.Ast.members (function Ast.Entry _ -> true | _ -> false)
    in
    if acts = [] then []
    else [ "<b>entry</b> / " ^ String.concat ", " (List.map escape_html acts) ]
  in
  let exit_ =
    let acts =
      action_names st.Ast.members (function Ast.Exit _ -> true | _ -> false)
    in
    if acts = [] then []
    else [ "<b>exit</b> / " ^ String.concat ", " (List.map escape_html acts) ]
  in
  entry @ exit_

(** Build an HTML table label for a state with entry/exit actions. *)
let html_state_label name extras =
  let buf = Buffer.create 128 in
  let ppf = Fmt.with_buffer buf in
  Fmt.pf ppf
    {|<<table border="0" cellborder="0" cellspacing="0" cellpadding="4">|};
  Fmt.pf ppf {|<tr><td>%s</td></tr>|} (escape_html name);
  Fmt.pf ppf {|<tr><td height="2"></td></tr><HR/>|};
  List.iter
    (Fmt.pf ppf
       {|<tr><td align="left"><font point-size="9">%s</font></td></tr>|})
    extras;
  Fmt.pf ppf {|</table>>|};
  Fmt.flush ppf ();
  Buffer.contents buf

let emit_leaf ppf ~ind ~prefix (st : Ast.def_state) =
  let id = node_id prefix st.name.data in
  let extras = state_annotations st in
  indent ppf ind;
  if extras = [] then
    Fmt.pf ppf
      {|"%s" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label="%s"];@.|}
      (escape_dot id) (escape_dot st.name.data)
  else
    let label = html_state_label st.name.data extras in
    Fmt.pf ppf
      {|"%s" [shape=box style="rounded,filled" fillcolor="#e8f0fe" color="#4285f4" fontcolor="#1a1a2e" label=%s];@.|}
      (escape_dot id) label

(* ── Choice nodes ─────────────────────────────────────────────────── *)

let emit_choice_node ppf ids ~ind ~prefix (c : Ast.def_choice) =
  let id = node_id prefix c.name.data in
  indent ppf ind;
  Fmt.pf ppf
    {|"%s" [shape=diamond style=filled fillcolor="#fff8e1" color="#f9ab00" fontcolor="#1a1a2e" label="%s"];@.|}
    (escape_dot id) (escape_dot c.name.data);
  List.iter
    (fun cm ->
      match cm with
      | Ast.If (guard_opt, te) ->
          let guard_str =
            match guard_opt with
            | Some (g : Ast.ident Ast.node) -> Some g.data
            | None -> Some "true"
          in
          let target = resolve_target ids ~prefix te.data.target in
          let acts = actions_of_trans_expr te.data in
          add_edge id target (edge_label "" guard_str acts)
      | Ast.Else te ->
          let target = resolve_target ids ~prefix te.data.target in
          let acts = actions_of_trans_expr te.data in
          add_edge id target (edge_label "else" None acts))
    c.members

(* ── State nodes ──────────────────────────────────────────────────── *)

let rec emit_composite ppf ids ~depth ~prefix (st : Ast.def_state) =
  let id = node_id prefix st.name.data in
  indent ppf depth;
  Fmt.pf ppf {|subgraph "cluster_%s" {@.|} (escape_dot id);
  indent ppf (depth + 1);
  Fmt.pf ppf {|label="%s";@.|} (escape_dot st.name.data);
  indent ppf (depth + 1);
  Fmt.pf ppf {|style="rounded,filled";@.|};
  indent ppf (depth + 1);
  Fmt.pf ppf {|fillcolor="#f8f9fa";@.|};
  indent ppf (depth + 1);
  Fmt.pf ppf {|color="#5f6368";@.|};
  indent ppf (depth + 1);
  Fmt.pf ppf {|fontname="Helvetica";@.|};
  indent ppf (depth + 1);
  Fmt.pf ppf {|"%s" [shape=point style=invis width=0.01 label=""];@.|}
    (escape_dot (anchor id));
  (* Child nodes *)
  List.iter
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state sub ->
          emit_state_node ppf ids ~depth:(depth + 1) ~prefix:id sub
      | Ast.Def_choice c ->
          emit_choice_node ppf ids ~ind:(depth + 1) ~prefix:id c
      | _ -> ())
    st.members;
  (* Initial transition inside composite *)
  List.iter
    (fun (ann : Ast.state_member Ast.node Ast.annotated) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Initial te ->
          let target = resolve_target ids ~prefix:id te.data.target in
          let acts = actions_of_trans_expr te.data in
          let init_id = id ^ ".__init__" in
          emit_initial ppf ~ind:(depth + 1) init_id;
          add_edge init_id target (edge_label "" None acts)
      | _ -> ())
    st.members;
  indent ppf depth;
  Fmt.pf ppf "}@."

and emit_state_node ppf ids ~depth ~prefix (st : Ast.def_state) =
  let id = node_id prefix st.name.data in
  if Check_env.state_has_substates st then
    emit_composite ppf ids ~depth ~prefix st
  else emit_leaf ppf ~ind:depth ~prefix st;
  (* Transitions from this state *)
  List.iter
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Transition tr -> (
          let signal = tr.signal.data in
          let guard =
            match tr.guard with Some g -> Some g.data | None -> None
          in
          let acts = actions_of_transition tr in
          match tr.action with
          | Ast.Transition te ->
              let target = resolve_target ids ~prefix te.data.target in
              add_edge id target (edge_label signal guard acts)
          | Ast.Do _ -> add_edge id id (edge_label signal guard acts))
      | _ -> ())
    st.members

(* ── Topology rendering ────────────────────────────────────────────── *)

let pp_topo_preamble ppf name =
  Fmt.pf ppf {|digraph "%s" {@.|} (escape_dot name);
  Fmt.pf ppf
    {|  compound=true;
  rankdir=LR;
  bgcolor=white;
  pad="0.4";
  node [fontname="Helvetica" fontsize=11];
  edge [fontname="Helvetica" fontsize=9 color="#5f6368" fontcolor="#1a1a2e"];
|}

let instance_style (kind : Ast.component_kind) =
  match kind with
  | Active -> ("#dcedc8", "#558b2f")
  | Passive -> ("#e8f0fe", "#4285f4")
  | Queued -> ("#fff3e0", "#e65100")

let emit_instance ppf ~ind name comp_name (kind : Ast.component_kind) =
  let fill, border = instance_style kind in
  indent ppf ind;
  if name = comp_name then
    Fmt.pf ppf
      {|"%s" [shape=box style="rounded,filled" fillcolor="%s" color="%s" fontcolor="#1a1a2e" label="%s"];@.|}
      (escape_dot name) fill border (escape_dot name)
  else
    Fmt.pf ppf
      {|"%s" [shape=box style="rounded,filled" fillcolor="%s" color="%s" fontcolor="#1a1a2e" label=<%s<br/><font point-size="9">&lt;%s&gt;</font>>];@.|}
      (escape_dot name) fill border (escape_html name) (escape_html comp_name)

(** Collect import names from the original (unflattened) topology. *)
let import_names (topo : Ast.def_topology) =
  List.filter_map
    (fun ann ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Top_import qi -> (
          match qi.data with
          | Ast.Unqualified id -> Some id.data
          | Ast.Qualified _ -> Some (Ast.string_of_qual_ident qi.data))
      | _ -> None)
    topo.Ast.members

(** Collect public instance names from a sub-topology (after flattening). *)
let sub_topology_instances tu name =
  let topos = Gen_ml.collect_topologies tu in
  match
    List.find_opt (fun (t : Ast.def_topology) -> t.Ast.name.data = name) topos
  with
  | None -> SSet.empty
  | Some sub ->
      let flat = Gen_ml.flatten_topology tu sub in
      List.fold_left
        (fun acc ann ->
          match (Ast.unannotate ann).Ast.data with
          | Ast.Comp_instance ci -> (
              match ci.instance.data with
              | Ast.Unqualified id -> SSet.add id.data acc
              | Ast.Qualified _ ->
                  SSet.add (Ast.string_of_qual_ident ci.instance.data) acc)
          | _ -> acc)
        SSet.empty flat.Ast.members

let connected_instances connections =
  List.fold_left
    (fun acc (conn : Ast.connection) ->
      let from = Gen_ml.pid_inst_name conn.from_port.data in
      let to_ = Gen_ml.pid_inst_name conn.to_port.data in
      SSet.add from (SSet.add to_ acc))
    SSet.empty connections

let pp_import_cluster ppf instances connected inst_import imp_name =
  let imp_instances =
    List.filter
      (fun (n, _, _) -> inst_import n = Some imp_name && SSet.mem n connected)
      instances
  in
  if imp_instances <> [] then begin
    Fmt.pf ppf {|  subgraph "cluster_%s" {@.|} (escape_dot imp_name);
    Fmt.pf ppf {|    label="%s";@.|} (escape_dot imp_name);
    Fmt.pf ppf {|    style="rounded,filled";@.|};
    Fmt.pf ppf {|    fillcolor="#f8f9fa";@.|};
    Fmt.pf ppf {|    color="#5f6368";@.|};
    Fmt.pf ppf {|    fontname="Helvetica";@.|};
    List.iter
      (fun (n, _inst, (comp : Ast.def_component)) ->
        emit_instance ppf ~ind:2 n comp.Ast.name.data comp.kind)
      imp_instances;
    Fmt.pf ppf "  }@."
  end

let add_connection_edges connections =
  List.iter
    (fun (conn : Ast.connection) ->
      let from_inst = Gen_ml.pid_inst_name conn.from_port.data in
      let to_inst = Gen_ml.pid_inst_name conn.to_port.data in
      let from_port = conn.from_port.data.port.data in
      let to_port = conn.to_port.data.port.data in
      add_edge from_inst to_inst
        (Fmt.str "%s → %s" (escape_html from_port) (escape_html to_port)))
    connections

let emit_top_level_instances ppf instances connected inst_import =
  List.iter
    (fun (n, _inst, (comp : Ast.def_component)) ->
      if inst_import n = None && SSet.mem n connected then
        emit_instance ppf ~ind:1 n comp.Ast.name.data comp.kind)
    instances

let emit_topology_edges ppf =
  List.iter
    (fun e ->
      if e.label = "" then
        Fmt.pf ppf {|  "%s" -> "%s";@.|} (escape_dot e.src) (escape_dot e.dst)
      else
        Fmt.pf ppf {|  "%s" -> "%s" [label=<%s> fontsize=9];@.|}
          (escape_dot e.src) (escape_dot e.dst) e.label)
    (List.rev !edges)

let pp_topology tu ppf (topo : Ast.def_topology) =
  let imports = import_names topo in
  let import_inst_sets =
    List.map (fun name -> (name, sub_topology_instances tu name)) imports
  in
  let flat = Gen_ml.flatten_topology tu topo in
  let instances = Gen_ml.resolve_topology_instances tu flat in
  let groups = Gen_ml.collect_direct_connections flat in
  let connections = Gen_ml.all_connections groups in
  let connected = connected_instances connections in
  edges := [];
  pp_topo_preamble ppf topo.Ast.name.data;
  let inst_import name =
    List.find_map
      (fun (imp, set) -> if SSet.mem name set then Some imp else None)
      import_inst_sets
  in
  List.iter (pp_import_cluster ppf instances connected inst_import) imports;
  emit_top_level_instances ppf instances connected inst_import;
  add_connection_edges connections;
  emit_topology_edges ppf;
  Fmt.pf ppf "}@."

(* ── Public API ────────────────────────────────────────────────────── *)

(* The edges, at the top level: a labelled edge between two nodes goes
   through a node of its own, which holds the label. *)
let emit_edges ppf composites edges =
  let node id =
    if SSet.mem id composites then escape_dot (anchor id) else escape_dot id
  in
  let clip attr id =
    if SSet.mem id composites then
      [ Fmt.str {|%s="cluster_%s"|} attr (escape_dot id) ]
    else []
  in
  let attrs = function [] -> "" | l -> " [" ^ String.concat " " l ^ "]" in
  let eid = ref 0 in
  List.iter
    (fun e ->
      if e.label = "" then
        Fmt.pf ppf {|  "%s" -> "%s"%s;@.|} (node e.src) (node e.dst)
          (attrs (clip "ltail" e.src @ clip "lhead" e.dst))
      else if e.src = e.dst then
        (* Self-loop: inline HTML label *)
        Fmt.pf ppf {|  "%s" -> "%s" [label=<%s>];@.|} (node e.src) (node e.dst)
          e.label
      else begin
        (* Cross-node: intermediate label node *)
        let id = Fmt.str "__e%d" !eid in
        incr eid;
        Fmt.pf ppf
          {|  "%s" [shape=plaintext fontcolor="#1a1a2e" fontname="Helvetica" fontsize=9 label=<%s>];@.|}
          id e.label;
        Fmt.pf ppf {|  "%s" -> "%s"%s;@.|} (node e.src) id
          (attrs ("arrowhead=none" :: clip "ltail" e.src));
        Fmt.pf ppf {|  "%s" -> "%s"%s;@.|} id (node e.dst)
          (attrs (clip "lhead" e.dst))
      end)
    edges

let pp ppf (sm : Ast.def_state_machine) =
  match sm.members with
  | None -> ()
  | Some members ->
      let name = sm.name.data in
      let ids = collect_ids members in
      let composites = collect_composites members in
      edges := [];
      pp_preamble ppf name;
      List.iter
        (fun ann ->
          match (Ast.unannotate ann).Ast.data with
          | Ast.Initial te ->
              let target = resolve_target ids ~prefix:"" te.data.target in
              let acts = actions_of_trans_expr te.data in
              emit_initial ppf ~ind:1 "__init__";
              add_edge "__init__" target (edge_label "" None acts)
          | Ast.Def_state st -> emit_state_node ppf ids ~depth:1 ~prefix:"" st
          | Ast.Def_choice c -> emit_choice_node ppf ids ~ind:1 ~prefix:"" c
          | _ -> ())
        members;
      emit_edges ppf composites (List.rev !edges);
      Fmt.pf ppf "}@."
