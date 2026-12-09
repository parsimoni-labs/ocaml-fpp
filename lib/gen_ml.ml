open Gen_ml_topology

let pf = Fmt.pf

(* {1:targets Targets} *)

type target = Unix | MacOS | Xen | Qubes | Hvt | Spt | Virtio | Muen | Genode

(* A target, with its names, the first one canonical, and the OS module that
   runs its main loop. *)
type entry_target = { tag : target; names : string list; os : string }

let target_table =
  let solo5 tag name = { tag; names = [ name ]; os = "Solo5_os" } in
  [
    { tag = Unix; names = [ "unix" ]; os = "Unix_os" };
    { tag = MacOS; names = [ "macosx"; "macos" ]; os = "Unix_os" };
    { tag = Xen; names = [ "xen" ]; os = "Xen_os" };
    { tag = Qubes; names = [ "qubes" ]; os = "Xen_os" };
    solo5 Hvt "hvt";
    solo5 Spt "spt";
    solo5 Virtio "virtio";
    solo5 Muen "muen";
    solo5 Genode "genode";
  ]

let targets = List.map (fun t -> t.tag) target_table
let entry_target tag = List.find (fun t -> t.tag = tag) target_table

let target_of_string s =
  let s = String.lowercase_ascii s in
  List.find_map
    (fun t -> if List.mem s t.names then Some t.tag else None)
    target_table

let string_of_target tag = List.hd (entry_target tag).names

(* {1:sm State machines} *)

let errors = Gen_ml_sm.errors
let pp = Gen_ml_sm.pp

(* {1:files Files} *)

type unit_ =
  | Sm of { module_ : string; def : Ast.def_state_machine }
  | Topology of topology

type entry = { name : string; force : string; os : string }

type file = {
  wrap : bool;
  module_types : (string * string) list;
  terms : term list;
  units : unit_ list;
  entry : entry option;
  selected : string list;
}

type job =
  | Library of {
      sms : Ast.def_state_machine list;
      topologies : Ast.def_topology list;
    }
  | Unikernel of {
      topologies : Ast.def_topology list;
      names : string list;
      target : target;
    }

(* The errors that ofpp check reports in the state machines [sms] of [tu],
   which the generator requires to have none, then those that keep the
   generator from spelling their states, choices and types in OCaml. *)
let sm_errors tu sms =
  let config =
    Check.config ~warning_spec:[ Check.Disable_all ] ~error_spec:[]
  in
  match
    Check.state_machines config tu
      (List.map (fun (sm : Ast.def_state_machine) -> sm.name.data) sms)
  with
  | [] -> List.concat_map Gen_ml_sm.errors sms
  | errors -> errors

(* The entry point of the topologies [topos] on [target], that forces the
   last group binding of the last one, inside the module of its topology when
   [wrap]. *)
let entry ~wrap target topos =
  let force (r : topology) =
    List.map
      (fun (g : group) -> if wrap then r.module_ ^ "." ^ g.name else g.name)
      r.groups
  in
  match List.rev (List.concat_map force topos) with
  | [] -> None
  | force :: _ ->
      Some
        {
          name =
            String.concat "+" (List.map (fun (r : topology) -> r.name) topos);
          force;
          os = (entry_target target).os;
        }

let v tu job =
  let sms, defs, selected =
    match job with
    | Library { sms; topologies } -> (sms, topologies, [])
    | Unikernel { topologies; names; _ } -> ([], topologies, names)
  in
  let topologies = Gen_ml_topology.v tu defs in
  let topology_errors = match topologies with Error ds -> ds | Ok _ -> [] in
  match (sm_errors tu sms @ topology_errors, topologies) with
  | [], Ok t ->
      let wrap = List.length sms + List.length defs > 1 in
      let entry =
        match job with
        | Library _ -> None
        | Unikernel { target; _ } -> entry ~wrap target t.topologies
      in
      Ok
        {
          wrap;
          module_types = t.module_types;
          terms = t.terms;
          units =
            List.map
              (fun (def : Ast.def_state_machine) ->
                Sm { module_ = Gen_ml_names.module_ [ def.name.data ]; def })
              sms
            @ List.map (fun r -> Topology r) t.topologies;
          entry;
          selected;
        }
  | errors, _ -> Error errors

(* {1:printers Printers} *)

let pp_arg ppf = function
  | Labelled (l, c) -> pf ppf " ~%s:%s" l c
  | Optional (l, c) -> pf ppf " ?%s:%s" l c
  | Positional c -> pf ppf " %s" c

(* Emit the call of the constructor of [i]. *)
let pp_call ppf (i : instance) =
  pf ppf "%s.%s" i.module_ i.constructor;
  List.iter (pp_arg ppf) i.args

(* Emit the call of [i] as a promise. *)
let pp_promise ppf (i : instance) =
  if i.sync then pf ppf "Lwt.return (";
  pp_call ppf i;
  if i.sync then pf ppf ")"

(* Emit the result [r] of a group binding. *)
let pp_result ppf = function
  | Last i -> pp_promise ppf i
  | Tuple is ->
      pf ppf "Lwt.return (%s)"
        (String.concat ", " (List.map (fun (i : instance) -> i.var) is))

(* Emit the lazy group binding [g]. Each group is a [lazy] value that
   memoises its result, so forcing it multiple times is safe. *)
let pp_group ppf (g : group) =
  pf ppf "@,@,let %s = lazy (" g.name;
  (match g.body with
  | Call -> ()
  | Chain { import; steps } ->
      (match import with
      | None -> ()
      | Some (prev, [ v ]) -> pf ppf "@,  let* %s = Lazy.force %s in" v prev
      | Some (prev, vs) ->
          pf ppf "@,  let* (%s) = Lazy.force %s in" (String.concat ", " vs) prev);
      List.iter
        (fun { binder; instance = i } ->
          pf ppf "@,  let%s %s = " (if i.sync then "" else "*") binder;
          pp_call ppf i;
          pf ppf " in")
        steps;
      pf ppf "@,  ");
  pp_result ppf g.result;
  pf ppf ")"

(* Emit the registration of the term [t]. *)
let pp_term ppf t =
  pf ppf "let %s =" t.binding;
  match t.source with
  | External { home; key } ->
      pf ppf " Mirage_runtime.register_arg @@@@ %s.%s" home key
  | Flag { doc; flag; spec } -> (
      pf ppf "@,  let doc = Cmdliner.Arg.info ~doc:%S [%S] in" doc flag;
      match spec with
      | Switch ->
          pf ppf
            "@,  Mirage_runtime.register_arg Cmdliner.Arg.(value & flag doc)"
      | Default { conv; default } ->
          pf ppf
            "@,\
            \  Mirage_runtime.register_arg Cmdliner.Arg.(value & opt %s %s doc)"
            conv default
      | Required { conv } ->
          pf ppf
            "@,\
            \  Mirage_runtime.register_arg Cmdliner.Arg.(required & opt (some \
             %s) None doc)"
            conv)

(* Emit the registrations of the terms [terms], each once. *)
let pp_terms ppf = function
  | [] -> ()
  | terms -> pf ppf "@[<v>%a@]@." Fmt.(list ~sep:cut pp_term) terms

(* A function that starts the next module declaration, after an empty line
   before the first one. *)
let module_breaker ppf =
  let first = ref true in
  fun () ->
    if !first then (
      pf ppf "@,";
      first := false);
    pf ppf "@,"

(* Emit the module types [module type X = P] of [module_types]. *)
let pp_module_type_decls ppf module_break module_types =
  List.iter
    (fun (m, p) ->
      module_break ();
      pf ppf "module type %s = %s" m p)
    module_types

(* Pretty-print topology body. Module aliases and functor applications are at
   top level, followed by one function per connection group. *)
let pp_topology_body ppf (r : topology) =
  let module_break = module_breaker ppf in
  List.iter
    (fun (i : instance) ->
      match i.definition with
      | Alias p ->
          module_break ();
          pf ppf "module %s = %s" i.module_ p
      | Given | Apply _ -> ())
    r.instances;
  List.iter
    (fun (i : instance) ->
      match i.definition with
      | Apply (f, ms) ->
          module_break ();
          pf ppf "module %s = %s" i.module_ f;
          List.iter (pf ppf "(%s)") ms
      | Given | Alias _ -> ())
    r.instances;
  if r.let_syntax then pf ppf "@,@,open Lwt.Syntax";
  List.iter (pp_group ppf) r.groups

(* Emit the code of the topology [r]. *)
let pp_topology ppf (r : topology) =
  pf ppf "@[<v>(* Generated by ofpp to-ml from topology %s *)" r.name;
  pp_topology_body ppf r;
  pf ppf "@]@."

(* Emit the signature [Sig { abstract_t; vals }]. *)
let pp_sig ppf (abstract_t, vals) =
  match (abstract_t, vals) with
  | false, [] -> pf ppf "sig end"
  | _ ->
      pf ppf "sig";
      if abstract_t then pf ppf "@,  type t";
      List.iter (fun (name, ty) -> pf ppf "@,  val %s : %s" name ty) vals;
      pf ppf "@,end"

(* The OCaml type of the value of [i]. *)
let value_type (i : instance) =
  match i.value with Unit -> "unit" | T -> i.module_ ^ ".t"

(* Emit module declarations for non-runtime instances. *)
let pp_mli_module_decls ppf (r : topology) module_break =
  List.iter
    (fun (i : instance) ->
      let decl fmt =
        module_break ();
        pf ppf fmt
      in
      match i.signature with
      | Undeclared -> ()
      | Named -> decl "module %s : %s" i.module_ i.module_
      | Path p -> decl "module %s : %s" i.module_ p
      | Alias_of p -> decl "module %s = %s" i.module_ p
      | Sig { abstract_t; vals } ->
          decl "module %s : %a" i.module_ pp_sig (abstract_t, vals))
    r.instances

(* Emit [val] declarations for lazy group bindings. *)
let pp_mli_val_decls ppf groups =
  List.iter
    (fun (g : group) ->
      let ret_type =
        match g.result with
        | Last i -> value_type i
        | Tuple is -> "(" ^ String.concat " * " (List.map value_type is) ^ ")"
      in
      pf ppf
        "@,\
         @,\
         val %s : %s Lwt.t Lazy.t@,\
         (** [%s] starts the instances of its connection group when forced. *)"
        g.name ret_type g.name)
    groups

(* Emit the interface of the topology [r], with the module types
   [module_types]. *)
let pp_topology_mli ppf (module_types, (r : topology)) =
  pf ppf "@[<v>(** Generated by ofpp to-ml from topology %s. *)" r.name;
  let module_break = module_breaker ppf in
  pp_module_type_decls ppf module_break module_types;
  pp_mli_module_decls ppf r module_break;
  pp_mli_val_decls ppf r.groups;
  pf ppf "@]@."

(* Emit [pp x] inside the module [name] that [opening] opens when [wrap]. *)
let pp_module ~wrap ~opening name pp ppf x =
  if wrap then pf ppf "@[<v>module %s %s@," name opening;
  pp ppf x;
  if wrap then pf ppf "end@]@."

let pp_entry_point ppf e =
  pf ppf
    "let mirage_runtime_delay_key = Mirage_runtime.register_arg @@@@ \
     Mirage_runtime.delay@.";
  pf ppf
    "let mirage_runtime_logs_key = Mirage_runtime.register_arg @@@@ \
     Mirage_runtime.logs@.";
  pf ppf "let cmdliner_stdlib_key = Mirage_runtime.register_arg @@@@@.";
  pf ppf
    "  Cmdliner_stdlib.setup ~backtrace:(Some true) \
     ~randomize_hashtables:(Some true) ()@.@.";
  pf ppf "let () =@.  let t =@.";
  pf ppf "    let open Lwt.Syntax in@.";
  pf ppf
    "    let* () = Lwt.return (Mirage_runtime.(with_argv (runtime_args ()) %S \
     (Mirage_bootvar.argv ()))) in@."
    e.name;
  pf ppf "    let _ = cmdliner_stdlib_key () in@.";
  pf ppf
    "    let* () = Mirage_sleep.ns (Duration.of_sec (mirage_runtime_delay_key \
     ())) in@.";
  pf ppf "    let reporter = Mirage_logs.create () in@.";
  pf ppf
    "    Mirage_runtime.set_level ~default:(Some Logs.Info) \
     (mirage_runtime_logs_key ());@.";
  pf ppf "    Logs.set_reporter reporter;@.";
  pf ppf
    "    let* _ = Mirage_crypto_rng_mirage.initialize (module \
     Mirage_crypto_rng.Fortuna) in@.";
  pf ppf "    Mirage_runtime.set_name %S;@." e.name;
  pf ppf "    let* _ = Lazy.force %s in@." e.force;
  pf ppf "    Lwt.return ()@.";
  pf ppf "  in@.";
  pf ppf "  %s.Main.run t; exit 0@." e.os

let pp_ml ppf f =
  pf ppf "[@@@@@@ocamlformat \"disable\"]@.";
  if f.module_types <> [] || f.entry <> None then (
    let module_break () = pf ppf "@," in
    pf ppf "@[<v>";
    pp_module_type_decls ppf module_break f.module_types;
    pf ppf "@]@.");
  let sms, topologies =
    List.partition_map
      (function
        | Sm { module_; def } -> Left (module_, def) | Topology r -> Right r)
      f.units
  in
  List.iter
    (fun (module_, def) ->
      pp_module ~wrap:f.wrap ~opening:"= struct" module_ Gen_ml_sm.pp ppf def)
    sms;
  pp_terms ppf f.terms;
  List.iter
    (fun (r : topology) ->
      pp_module ~wrap:f.wrap ~opening:"= struct" r.module_ pp_topology ppf r)
    topologies;
  Option.iter (pp_entry_point ppf) f.entry

(* The doc comment of an interface whose topologies [names] declare nothing. *)
let empty_mli_doc = function
  | [ t ] ->
      Fmt.str
        "(** Generated by ofpp to-ml from topology %s, which declares nothing. \
         *)\n"
        t
  | ts ->
      Fmt.str
        "(** Generated by ofpp to-ml from topologies %s, which declare \
         nothing. *)\n"
        (String.concat ", " ts)

(* [text] with formatting disabled after its first line when that line is a
   doc comment, so that the interface opens with its documentation. The blank
   line keeps the doc comment off the attribute (warning 50). *)
let ocamlformat_disabled_after_doc text =
  let off = "[@@@ocamlformat \"disable\"]\n" in
  match String.index_opt text '\n' with
  | Some i when String.starts_with ~prefix:"(**" text ->
      String.sub text 0 (i + 1)
      ^ "\n" ^ off
      ^ String.sub text (i + 1) (String.length text - i - 1)
  | _ -> off ^ text

(* [s] with one newline after its last character that is not a space or a
   newline. *)
let trim_trailing_newlines s =
  let n = String.length s in
  let i = ref (n - 1) in
  while !i >= 0 && (s.[!i] = '\n' || s.[!i] = ' ') do
    decr i
  done;
  String.sub s 0 (!i + 1) ^ "\n"

let pp_mli ppf f =
  let topologies =
    List.filter_map (function Topology r -> Some r | Sm _ -> None) f.units
  in
  let text =
    Fmt.str "%t" (fun ppf ->
        if f.wrap then
          List.iter
            (fun (m, p) -> pf ppf "module type %s = %s@." m p)
            f.module_types;
        List.iter
          (fun (r : topology) ->
            let module_types = if f.wrap then [] else f.module_types in
            pp_module ~wrap:f.wrap ~opening:": sig" r.module_ pp_topology_mli
              ppf (module_types, r))
          topologies)
  in
  let text = if text = "" then empty_mli_doc f.selected else text in
  Fmt.string ppf (trim_trailing_newlines (ocamlformat_disabled_after_doc text))
