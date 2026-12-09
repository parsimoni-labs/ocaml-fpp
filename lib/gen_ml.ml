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

(* {1:files Files} *)

type unit_ =
  | Sm of { module_ : string; machine : Gen_ml_sm.t option }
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

(* The units of the state machines [sms] of [tu], each with its module, or
   the errors that ofpp check reports in them, which the generator requires
   to have none, or else those of their plans. *)
let sm_units tu sms =
  let config =
    Check.config ~warning_spec:[ Check.Disable_all ] ~error_spec:[]
  in
  let unit_ ((def : Ast.def_state_machine), module_) =
    Result.map (fun machine -> Sm { module_; machine }) (Gen_ml_sm.v def)
  in
  match
    Check.state_machines config tu
      (List.map (fun ((sm : Ast.def_state_machine), _) -> sm.name.data) sms)
  with
  | [] -> (
      match
        List.partition_map
          (function Ok u -> Left u | Error e -> Right e)
          (List.map unit_ sms)
      with
      | units, [] -> Ok units
      | _, errors -> Error (List.concat errors))
  | errors -> Error errors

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

(* The state machines of [tu] and of its modules, each with its full name. *)
let state_machines (tu : Ast.translation_unit) =
  List.filter_map
    (fun (path, ann) ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_state_machine (sm : Ast.def_state_machine) ->
          Some (String.concat "." (path @ [ sm.name.data ]), sm)
      | _ -> None)
    (Ast.in_modules tu.tu_members)

(* The definitions [defs] among [all], each once, by its full name: a unit of
   the file. *)
let units_of defs all =
  Gen_ml_names.first_of ~key:fst
    (List.filter (fun (_, d) -> List.memq d defs) all)

let v tu job =
  let sms, defs, selected =
    match job with
    | Library { sms; topologies } -> (sms, topologies, [])
    | Unikernel { topologies; names; _ } -> ([], topologies, names)
  in
  let sms = units_of sms (state_machines tu)
  and topologies = units_of defs (Topology.topologies tu) in
  let parts =
    Gen_ml_names.name_parts (List.map fst sms @ List.map fst topologies)
  in
  let module_ full = Gen_ml_names.module_ (parts full) in
  let clashes =
    Gen_ml_names.clashes ~scope:[] "module"
      (List.map
         (fun (full, (d : Ast.def_state_machine)) ->
           (Fmt.str "state machine '%s'" full, d.name, module_ full))
         sms
      @ List.map
          (fun (full, (d : Ast.def_topology)) ->
            (Fmt.str "topology '%s'" full, d.name, module_ full))
          topologies)
  in
  let sms = List.map (fun (full, d) -> (d, module_ full)) sms
  and defs = List.map (fun (full, d) -> (d, module_ full)) topologies in
  match (clashes, sm_units tu sms, Gen_ml_topology.v tu defs) with
  | [], Ok sms, Ok t ->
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
          units = sms @ List.map (fun r -> Topology r) t.topologies;
          entry;
          selected;
        }
  | clashes, sms, topologies ->
      let errors = function Ok _ -> [] | Error ds -> ds in
      Error (clashes @ errors sms @ errors topologies)

(* {1:printers Printers} *)

(* {2:sm_printers State machines} *)

module Sm = Gen_ml_sm

(* Where the code of a state machine runs: in [step], where the machine is
   [t], or in [create] and the choice functions, where only its context is,
   as [ctx]. *)
type site = Step | Ctx

let pp_sm_call ~site ppf (c : Sm.call) =
  pf ppf "%s %s" c.fn (match site with Step -> "t.ctx" | Ctx -> "ctx");
  Option.iter (pf ppf " %s") c.arg

(* Emit the effect_ [e] of a transition of the state machine [m], each line
   indented by [indent]. *)
let pp_effect (m : Sm.t) ~site ~indent ppf (e : Sm.effect_) =
  List.iter (pf ppf "@,%s%a;" indent (pp_sm_call ~site)) e.run;
  match e.goto with
  | Stay -> pf ppf "@,%st" indent
  | Choice c -> pf ppf "@,%s%a" indent (pp_sm_call ~site) c
  | State s -> (
      match (m.ctx, site) with
      | None, _ -> pf ppf "@,%s{ state = State %s }" indent s
      | Some _, Step -> pf ppf "@,%s{ t with state = State %s }" indent s
      | Some _, Ctx -> pf ppf "@,%s{ state = State %s; ctx }" indent s)

let pp_type_def ppf (td : Sm.type_def) =
  match td.rhs with
  | Variant cs ->
      pf ppf "@,@,type %s =" td.name;
      List.iter (pf ppf "@,  | %s") cs
  | Record fields ->
      pf ppf "@,@,type %s = {" td.name;
      List.iter (fun (f, t) -> pf ppf "@,  %s : %s;" f t) fields;
      pf ppf "@,}"
  | Abbrev t -> pf ppf "@,@,type %s = %s" td.name t

let pp_choice m ppf (keyword, (c : Sm.choice)) =
  pf ppf "@,@,  %s %s ctx%a =" keyword c.fn
    Fmt.(option (any " " ++ string))
    c.param;
  let branch e = pf ppf "%a)" (pp_effect m ~site:Ctx ~indent:"      ") e in
  pf ppf "@,    if %a then (" (pp_sm_call ~site:Ctx) c.guard;
  branch c.if_;
  pf ppf "@,    else (";
  branch c.else_

let pp_case m ~state ppf (c : Sm.case) =
  pf ppf "@,    | State %s, %s%a ->" state c.signal
    Fmt.(option (any " " ++ string))
    c.var;
  let effect_ = pp_effect m ~site:Step ~indent:"        " in
  match c.guard with
  | None -> effect_ ppf c.effect_
  | Some g ->
      pf ppf "@,        if %a then begin" (pp_sm_call ~site:Step) g;
      effect_ ppf c.effect_;
      pf ppf "@,        end@,        else t"

let pp_step m ppf (s : Sm.step) =
  pf ppf "@,@,  let step t signal =";
  pf ppf "@,    match t.state, signal with";
  List.iter
    (fun (l : Sm.leaf_step) ->
      List.iter (pp_case m ~state:l.state ppf) l.cases;
      if l.others then pf ppf "@,    | State %s, _ -> t" l.state)
    s.leaves;
  if s.catch_all then pf ppf "@,    | _ -> t"

let pp_functor ppf (m : Sm.t) =
  pf ppf "@,@,module Make%a : sig"
    Fmt.(list ~sep:nop (fun ppf (p, mt) -> pf ppf " (%s : %s)" p mt))
    m.params;
  pf ppf "@,  type t";
  pf ppf "@,  val create : %s -> t" (Option.value ~default:"unit" m.ctx);
  pf ppf "@,  val state : t -> any";
  if m.step <> None then pf ppf "@,  val step : t -> signal -> t";
  pf ppf "@,end = struct";
  (match m.ctx with
  | Some ctx -> pf ppf "@,  type t = { state : any; ctx : %s }" ctx
  | None -> pf ppf "@,  type t = { state : any }");
  pf ppf "@,@,  let state t = t.state";
  List.iteri
    (fun i c ->
      let keyword =
        match (i, m.rec_) with
        | 0, true -> "let rec"
        | 0, false -> "let"
        | _ -> "and"
      in
      pp_choice m ppf (keyword, c))
    m.choices;
  Option.iter (pp_step m ppf) m.step;
  pf ppf "@,@,  let create %s =" (if m.ctx = None then "()" else "ctx");
  pp_effect m ~site:Ctx ~indent:"    " ppf m.create;
  pf ppf "@,end"

(* Emit the module of the state machine [m]. *)
let pp_sm ppf (m : Sm.t) =
  pf ppf "@[<v>(* Generated by ofpp to-ml from state machine %s *)" m.name;
  List.iter (pp_type_def ppf) m.types;
  List.iter (fun (_, t) -> pf ppf "@,type %s" t) m.states;
  pf ppf "@,@,type _ state =";
  List.iter (fun (c, t) -> pf ppf "@,  | %s : %s state" c t) m.states;
  pf ppf "@,@,type any = State : _ state -> any";
  if m.signals <> [] then (
    pf ppf "@,@,type signal =";
    List.iter
      (function
        | c, None -> pf ppf "@,  | %s" c
        | c, Some t -> pf ppf "@,  | %s of %s" c t)
      m.signals);
  List.iter
    (fun (name, vals) ->
      pf ppf "@,@,module type %s = sig" name;
      pf ppf "@,  type ctx";
      List.iter (fun (v, t) -> pf ppf "@,  val %s : %s" v t) vals;
      pf ppf "@,end")
    m.module_types;
  pp_functor ppf m;
  pf ppf "@]@."

(* {2:topology_printers Topologies} *)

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

let pp_topology_doc ppf (r : topology) =
  pf ppf "(** Generated by ofpp to-ml from topology %s. *)" r.name

(* Emit, after the line [first], the interface of the topology [r], with the
   module types [module_types]. *)
let pp_topology_mli ~first ppf (module_types, (r : topology)) =
  pf ppf "@[<v>%t" first;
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

let ocamlformat_disabled ppf = pf ppf "[@@@@@@ocamlformat \"disable\"]"

(* Emit the line that disables ocamlformat, an empty line if [blank], then
   the module types [module_types] of a file, one per line. *)
let pp_prelude ~blank ppf module_types =
  pf ppf "@[<v>%t" ocamlformat_disabled;
  if blank then pf ppf "@,";
  pp_module_type_decls ppf (fun () -> pf ppf "@,") module_types;
  pf ppf "@]@."

let pp_ml ppf f =
  pp_prelude ~blank:(f.module_types <> [] || f.entry <> None) ppf f.module_types;
  let sms, topologies =
    List.partition_map
      (function
        | Sm { module_; machine } -> Left (module_, machine)
        | Topology r -> Right r)
      f.units
  in
  List.iter
    (fun (module_, machine) ->
      pp_module ~wrap:f.wrap ~opening:"= struct" module_
        Fmt.(option pp_sm)
        ppf machine)
    sms;
  pp_terms ppf f.terms;
  List.iter
    (fun (r : topology) ->
      pp_module ~wrap:f.wrap ~opening:"= struct" r.module_ pp_topology ppf r)
    topologies;
  Option.iter (pp_entry_point ppf) f.entry

(* The doc comment of an interface whose topologies [names] declare nothing. *)
let pp_empty_mli_doc ppf = function
  | [ t ] ->
      pf ppf
        "(** Generated by ofpp to-ml from topology %s, which declares nothing. \
         *)"
        t
  | ts ->
      pf ppf
        "(** Generated by ofpp to-ml from topologies %s, which declare \
         nothing. *)"
        (String.concat ", " ts)

(* The interface opens with its doc comment, if it has one, then disables
   ocamlformat. The blank line keeps the doc comment off the attribute
   (warning 50). *)
let pp_mli ppf f =
  let topologies =
    List.filter_map (function Topology r -> Some r | Sm _ -> None) f.units
  in
  match (f.wrap, topologies) with
  | _, [] ->
      pf ppf "%a@.@.%t@." pp_empty_mli_doc f.selected ocamlformat_disabled
  | false, [ r ] ->
      pf ppf "%a@.@." pp_topology_doc r;
      pp_topology_mli ~first:ocamlformat_disabled ppf (f.module_types, r)
  | _, rs ->
      pp_prelude ~blank:false ppf f.module_types;
      List.iter
        (fun r ->
          pp_module ~wrap:true ~opening:": sig" r.module_
            (pp_topology_mli ~first:(fun ppf -> pp_topology_doc ppf r))
            ppf ([], r))
        rs
