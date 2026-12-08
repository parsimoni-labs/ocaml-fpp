(** FPP topology to F Prime Visual JSON.

    Produces JSON files compatible with
    {{:https://github.com/fprime-community/fprime-visual}fprime-visual}. *)

module SSet = Set.Make (String)
module J = Jsont.Json

(* ── Helpers ─────────────────────────────────────────────────────── *)

let index_of x xs =
  let rec go i = function
    | [] -> 0
    | y :: _ when String.equal y x -> i
    | _ :: rest -> go (i + 1) rest
  in
  go 0 xs

let connected_instances connections =
  List.fold_left
    (fun acc (c : Topology.connection) ->
      SSet.add c.from.instance (SSet.add c.to_.instance acc))
    SSet.empty connections

(* ── Column layering via Kahn's algorithm ────────────────────────── *)

let compute_layers names connections =
  let seen_edge = Hashtbl.create 64 in
  let succ_of = Hashtbl.create 16 in
  let in_deg = Hashtbl.create 16 in
  List.iter
    (fun n ->
      Hashtbl.replace succ_of n [];
      Hashtbl.replace in_deg n 0)
    names;
  List.iter
    (fun (c : Topology.connection) ->
      let src = c.from.instance and dst = c.to_.instance in
      if
        src <> dst && Hashtbl.mem in_deg src && Hashtbl.mem in_deg dst
        && not (Hashtbl.mem seen_edge (src, dst))
      then begin
        Hashtbl.replace seen_edge (src, dst) ();
        Hashtbl.replace succ_of src
          (dst :: (try Hashtbl.find succ_of src with Not_found -> []));
        Hashtbl.replace in_deg dst
          (1 + try Hashtbl.find in_deg dst with Not_found -> 0)
      end)
    connections;
  let layer = Hashtbl.create 16 in
  List.iter (fun n -> Hashtbl.replace layer n 0) names;
  let queue = Queue.create () in
  Hashtbl.iter (fun n d -> if d = 0 then Queue.push n queue) in_deg;
  while not (Queue.is_empty queue) do
    let n = Queue.pop queue in
    let l = Hashtbl.find layer n in
    List.iter
      (fun s ->
        if l + 1 > Hashtbl.find layer s then Hashtbl.replace layer s (l + 1);
        let d = Hashtbl.find in_deg s - 1 in
        Hashtbl.replace in_deg s d;
        if d = 0 then Queue.push s queue)
      (Hashtbl.find succ_of n)
  done;
  layer

(* ── JSON construction helpers ───────────────────────────────────── *)

let jname s = J.name s
let jmem k v = J.mem (jname k) v
let jobject fields = J.object' fields
let jarray items = J.list items
let jstring s = J.string s
let jint n = J.int n

(* ── Port tracking ───────────────────────────────────────────────── *)

(* A port number that FPP could not assign is shown as 0. *)
let number (e : Topology.endpoint) = Option.value e.index ~default:0

(* The ports of each instance in the order of their first connection, and the
   numbers that the connections use on each port, in increasing order. *)
let port_tables connections =
  let out_order = Hashtbl.create 16 in
  let in_order = Hashtbl.create 16 in
  let numbers = Hashtbl.create 32 in
  let add order (e : Topology.endpoint) =
    let names = try Hashtbl.find order e.instance with Not_found -> [] in
    if not (List.mem e.port names) then
      Hashtbl.replace order e.instance (names @ [ e.port ]);
    let key = (order == out_order, e.instance, e.port) in
    let ns = try Hashtbl.find numbers key with Not_found -> [] in
    Hashtbl.replace numbers key (List.sort_uniq Int.compare (number e :: ns))
  in
  List.iter
    (fun (c : Topology.connection) ->
      add out_order c.from;
      add in_order c.to_)
    connections;
  let numbers ~out inst port =
    try Hashtbl.find numbers (out, inst, port) with Not_found -> []
  in
  (in_order, out_order, numbers)

(* ── Connection tuples ───────────────────────────────────────────── *)

let build_connection_tuples connections inst_pos in_order out_order =
  List.map
    (fun (c : Topology.connection) ->
      let src = c.from.instance and dst = c.to_.instance in
      let src_col, src_comp = Hashtbl.find inst_pos src in
      let dst_col, dst_comp = Hashtbl.find inst_pos dst in
      let src_pi =
        index_of c.from.port
          (try Hashtbl.find out_order src with Not_found -> [])
      in
      let dst_pi =
        index_of c.to_.port
          (try Hashtbl.find in_order dst with Not_found -> [])
      in
      ( (src_col, src_comp, src_pi, number c.from),
        (dst_col, dst_comp, dst_pi, number c.to_) ))
    connections

(* ── JSON builders ───────────────────────────────────────────────── *)

let build_columns_json columns in_order out_order numbers =
  let port_json ~out inst names =
    List.map
      (fun pn ->
        jobject
          [
            jmem "name" (jstring pn);
            jmem "portNumbers" (jarray (List.map jint (numbers ~out inst pn)));
          ])
      names
  in
  Array.to_list
    (Array.map
       (fun col ->
         jarray
           (List.map
              (fun (n, _) ->
                let out_names =
                  try Hashtbl.find out_order n with Not_found -> []
                in
                let in_names =
                  try Hashtbl.find in_order n with Not_found -> []
                in
                jobject
                  [
                    jmem "instanceName" (jstring n);
                    jmem "inputPorts" (jarray (port_json ~out:false n in_names));
                    jmem "outputPorts"
                      (jarray (port_json ~out:true n out_names));
                  ])
              col))
       columns)

let build_connections_json conn_tuples =
  List.map
    (fun ((sc, si, sp, sn), (dc, di, dp, dn)) ->
      jarray
        [
          jarray [ jint sc; jint si; jint sp; jint sn ];
          jarray [ jint dc; jint di; jint dp; jint dn ];
        ])
    conn_tuples

(* ── Topology → FPV JSON ────────────────────────────────────────── *)

let pp_json ppf (t : Topology.t) =
  let connections = Topology.connections t.env t.members in
  let connected = connected_instances connections in
  let instances =
    List.filter (fun (n, _) -> SSet.mem n connected) (Topology.instances t)
  in
  let names = List.map fst instances in
  (* Column assignments *)
  let layer_of = compute_layers names connections in
  let max_layer =
    List.fold_left
      (fun acc n -> max acc (try Hashtbl.find layer_of n with Not_found -> 0))
      0 names
  in
  let columns = Array.init (max_layer + 1) (fun _ -> ref []) in
  List.iter
    (fun ((n, _) as inst) ->
      let l = try Hashtbl.find layer_of n with Not_found -> 0 in
      columns.(l) := !(columns.(l)) @ [ inst ])
    instances;
  let columns = Array.map (fun r -> !r) columns in
  (* Instance positions *)
  let inst_pos = Hashtbl.create 16 in
  Array.iteri
    (fun ci col ->
      List.iteri (fun ii (n, _) -> Hashtbl.replace inst_pos n (ci, ii)) col)
    columns;
  (* Port tables and connection tuples *)
  let in_order, out_order, numbers = port_tables connections in
  let conn_tuples =
    build_connection_tuples connections inst_pos in_order out_order
  in
  (* Assemble JSON *)
  let column_json = build_columns_json columns in_order out_order numbers in
  let conn_json = build_connections_json conn_tuples in
  let json =
    jobject
      [
        jmem "columns" (jarray column_json);
        jmem "connections" (jarray conn_json);
      ]
  in
  Jsont.pp_json ppf json;
  Fmt.pf ppf "@."

let pp_topology tu ppf (topo : Ast.def_topology) =
  Option.iter (pp_json ppf) (Topology.of_definition tu topo)
