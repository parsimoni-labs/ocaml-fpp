open Gen_ml_names

type rhs =
  | Variant of string list
  | Record of (string * string) list
  | Abbrev of string

type type_def = { name : string; rhs : rhs }
type call = { fn : string; arg : string option }
type goto = Stay | State of string | Choice of call
type effect_ = { run : call list; goto : goto }

type choice = {
  fn : string;
  param : string option;
  guard : call;
  if_ : effect_;
  else_ : effect_;
}

type case = {
  signal : string;
  var : string option;
  guard : call option;
  effect_ : effect_;
}

type leaf_step = { state : string; cases : case list; others : bool }
type step = { leaves : leaf_step list; catch_all : bool }

type t = {
  name : string;
  types : type_def list;
  states : (string * string) list;
  signals : (string * string option) list;
  module_types : (string * (string * string) list) list;
  params : (string * string) list;
  ctx : string option;
  choices : choice list;
  rec_ : bool;
  step : step option;
  create : effect_;
}

(* {1:builder Builder} *)

let ( let* ) = Result.bind

(* The values of [rs], or the errors of each of them that is one. *)
let all rs =
  match
    List.partition_map (function Ok x -> Left x | Error e -> Right e) rs
  with
  | xs, [] -> Ok xs
  | _, errors -> Error (List.concat errors)

(* An action or a guard: its name, its OCaml value, and the OCaml type of its
   value, if any. *)
type op = { id : Ast.ident Ast.node; value : string; arg : string option }

(* A signal: its name, its OCaml constructor, the OCaml type of its value, if
   any, and the variable of that value. *)
type signal = {
  sid : Ast.ident Ast.node;
  ctor : string;
  type_ : string option;
  var : string option;
}

(* A type definition: its name, its code and the OCaml spellings of its
   constants, which are constructors, or of its fields. *)
type typedef = {
  tid : Ast.ident Ast.node;
  def : type_def;
  members : [ `Constructor | `Field ] * spelling list;
}

(* The definitions of a state machine body that its code reads. *)
type defs = {
  actions : op list;
  guards : op list;
  signals : signal list;
  typedefs : typedef list;
}

let ocaml_type (tn : Ast.type_name Ast.node) = ocaml_type_of_fpp_type tn.data

let op (id : Ast.ident Ast.node) type_ =
  { id; value = value [ id.data ]; arg = Option.map ocaml_type type_ }

let typedef (id : Ast.ident Ast.node) members rhs =
  { tid = id; def = { name = value [ id.data ]; rhs }; members }

let typedef_of : Ast.state_machine_member -> _ = function
  | Def_enum e ->
      let constants =
        List.map
          (fun ann ->
            let (c : Ast.def_enum_constant) = (Ast.unannotate ann).Ast.data in
            ( Fmt.str "constant '%s.%s'" e.name.data c.name.data,
              c.name,
              enum_constructor c.name.data ))
          e.constants
      in
      Some
        (typedef e.name (`Constructor, constants)
           (Variant (List.map (fun (_, _, c) -> c) constants)))
  | Def_struct s ->
      let fields =
        List.map
          (fun ann ->
            let (m : Ast.struct_type_member) = (Ast.unannotate ann).Ast.data in
            let t = ocaml_type m.type_ in
            ( ( Fmt.str "field '%s.%s'" s.name.data m.name.data,
                m.name,
                value [ m.name.data ] ),
              match m.size with None -> t | Some _ -> t ^ " array" ))
          s.members
      in
      Some
        (typedef s.name
           (`Field, List.map fst fields)
           (Record (List.map (fun ((_, _, f), t) -> (f, t)) fields)))
  | Def_array a ->
      Some
        (typedef a.name (`Field, [])
           (Abbrev (ocaml_type a.elt_type ^ " array")))
  | Def_alias_type a ->
      Some (typedef a.name (`Field, []) (Abbrev (ocaml_type a.type_)))
  | _ -> None

let defs members =
  let empty = { actions = []; guards = []; signals = []; typedefs = [] } in
  List.fold_right
    (fun ann d ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_action a -> { d with actions = op a.name a.type_ :: d.actions }
      | Def_guard g -> { d with guards = op g.name g.type_ :: d.guards }
      | Def_signal s ->
          let signal =
            {
              sid = s.name;
              ctor = module_ [ s.name.data ];
              type_ = Option.map ocaml_type s.type_;
              var = Option.map (fun _ -> value [ s.name.data ]) s.type_;
            }
          in
          { d with signals = signal :: d.signals }
      | m -> (
          match typedef_of m with
          | Some td -> { d with typedefs = td :: d.typedefs }
          | None -> d))
    members empty

(* The functor parameters of the actions and of the guards, and their module
   types. *)
let actions_param = "A"
let actions_type = "ACTIONS"
let guards_param = "G"
let guards_type = "GUARDS"

(* The parameters of [Make] and the type of the context, when there are
   actions or guards: that of the actions, which the guards share. *)
let functor_params d =
  let ctx m = m ^ ".ctx" in
  match (d.actions, d.guards) with
  | [], [] -> ([], None)
  | _ :: _, [] -> ([ (actions_param, actions_type) ], Some (ctx actions_param))
  | [], _ :: _ -> ([ (guards_param, guards_type) ], Some (ctx guards_param))
  | _ :: _, _ :: _ ->
      ( [
          (actions_param, actions_type);
          (guards_param, guards_type ^ " with type ctx = " ^ ctx actions_param);
        ],
        Some (ctx actions_param) )

(* The module type [name] of the actions or guards [ops], each a function of
   the context and of its value, if any, that returns [result]. *)
let module_type name result ops =
  match ops with
  | [] -> []
  | _ ->
      [
        ( name,
          List.map
            (fun o ->
              ( o.value,
                String.concat " -> "
                  (("ctx" :: Option.to_list o.arg) @ [ result ]) ))
            ops );
      ]

(* A state machine as its builder sees it: its name, its state tree, its leaf
   states and choices, each with its OCaml names, and its actions and
   guards. *)
type sm = {
  sm : string;
  names : Check_env.sm_names;
  leaves : (string * Ast.def_state Ast.node) list;
  choices : (string * Ast.def_choice Ast.node) list;
  leaf_ctor : string -> string;
  leaf_type : string -> string;
  choice_fn : string -> string;
  actions : op list;
  guards : op list;
}

let sm_of (def : Ast.def_state_machine) (d : defs) members =
  let names = Check_env.sm_names members in
  let leaves = Check_env.leaves names in
  let choices =
    List.filter_map
      (function
        | q, Check_env.Choice c -> Some (q, c) | _, Check_env.State _ -> None)
      (Check_env.nodes names)
  in
  let leaf_parts = name_parts (List.map fst leaves) in
  let choice_parts = name_parts (List.map fst choices) in
  {
    sm = def.name.data;
    names;
    leaves;
    choices;
    leaf_ctor = (fun q -> module_ (leaf_parts q));
    leaf_type = (fun q -> value (leaf_parts q));
    choice_fn = (fun q -> value ("enter" :: choice_parts q));
    actions = d.actions;
    guards = d.guards;
  }

(* {2:spellings Spellings} *)

(* The types that the generated module defines whatever the state machine. *)
let generated_types = [ "state"; "any"; "signal" ]

let not_constructor ~scope ((what, id, n) : spelling) =
  match n.[0] with
  | 'A' .. 'Z' -> None
  | _ ->
      Some
        (error ~scope id.loc
           "%s has no OCaml constructor: %s is not capitalised" what n)

(* The errors of the OCaml names of the leaf states and choices of [b] and of
   the definitions [d]. *)
let spelling_errors b d =
  let scope = [ (`State_machine, b.sm) ] in
  let leaf f (q, (st : Ast.def_state Ast.node)) =
    (Fmt.str "state '%s'" q, st.data.name, f q)
  in
  let ctors = List.map (leaf b.leaf_ctor) b.leaves in
  let types =
    List.map (leaf b.leaf_type) b.leaves
    @ List.map
        (fun td -> (Fmt.str "type '%s'" td.tid.data, td.tid, td.def.name))
        d.typedefs
  in
  let fns =
    List.map
      (fun (q, (c : Ast.def_choice Ast.node)) ->
        (Fmt.str "choice '%s'" q, c.data.name, b.choice_fn q))
      b.choices
  in
  let constructors cs =
    List.filter_map (not_constructor ~scope) cs
    @ clashes ~scope "constructor" cs
  in
  let signals =
    List.map
      (fun s -> (Fmt.str "signal '%s'" s.sid.data, s.sid, s.ctor))
      d.signals
  in
  let vars =
    List.filter_map
      (fun s ->
        Option.map (fun v -> (Fmt.str "signal '%s'" s.sid.data, s.sid, v)) s.var)
      d.signals
  in
  let members td =
    match td.members with
    | `Constructor, cs -> constructors cs
    | `Field, fs -> clashes ~scope "field" fs
  in
  let ops what os =
    clashes ~scope "value"
      (List.map (fun o -> (Fmt.str "%s '%s'" what o.id.data, o.id, o.value)) os)
  in
  constructors ctors
  @ clashes ~scope ~taken:generated_types "type name" types
  @ clashes ~scope "function" fns
  @ constructors signals
  @ clashes ~scope ~taken:[ "t" ] "variable" vars
  @ List.concat_map members d.typedefs
  @ ops "action" d.actions @ ops "guard" d.guards

(* {2:resolution Transitions} *)

(* The error at [loc] of a state machine that Check rejects, whose code
   cannot be written. *)
let unchecked b loc what =
  Error
    [
      error
        ~scope:[ (`State_machine, b.sm) ]
        loc "%s, which ofpp check rejects" what;
    ]

(* What the target [qi] of a transition in the state [scope] names. *)
let target b ~scope (qi : Ast.qual_ident Ast.node) =
  match Check_env.target_node b.names ~scope qi with
  | Some n -> Ok n
  | None -> unchecked b qi.loc "a target that names nothing"

(* Where entering [n], the target at [loc], ends, with the states with
   substates that it passes through and their initial transitions. *)
let entered b loc n =
  match Check_env.enter b.names n with
  | Some e -> Ok e
  | None -> unchecked b loc "a target that enters no state"

(* The choices that the branches of the choice [q] enter. *)
let next_choices b (q, (c : Ast.def_choice Ast.node)) =
  all
    (List.map
       (fun (te : Ast.transition_expr Ast.node) ->
         let qi = te.data.target in
         let* n = target b ~scope:(Check_env.scope_of q) qi in
         let* _, final = entered b qi.loc n in
         match final with
         | q', Check_env.Choice _ -> Ok [ q' ]
         | _, Check_env.State _ -> Ok [])
       (Check_env.choice_transitions c.data))
  |> Result.map List.concat

(* The choices of [b] whose functions take the value of the signal: those
   that use a typed action or guard, or that enter such a choice. The other
   actions that a choice runs, those of the states that it exits and enters,
   take no value. *)
let valued b next =
  let typed ops (id : Ast.ident Ast.node) =
    List.exists (fun o -> o.id.data = id.data && o.arg <> None) ops
  in
  let local (_, (c : Ast.def_choice Ast.node)) =
    typed b.guards c.data.guard
    || List.exists (typed b.actions)
         (c.data.if_.data.actions @ c.data.else_.data.actions)
  in
  let locals =
    List.filter_map (fun c -> if local c then Some (fst c) else None) b.choices
  in
  let rec reaches seen q =
    List.mem q locals
    || List.exists
         (fun q' -> (not (List.mem q' seen)) && reaches (q' :: seen) q')
         (Option.value ~default:[] (List.assoc_opt q next))
  in
  List.filter (fun q -> reaches [ q ] q) (List.map fst b.choices)

(* The call of the action or guard [id] of [ops], the values of [param],
   which takes the value [value] of the signal when it is typed. *)
let call b ~what ~param ops ~value (id : Ast.ident Ast.node) =
  match List.find_opt (fun o -> o.id.data = id.data) ops with
  | None -> unchecked b id.loc ("an undefined " ^ what)
  | Some o -> (
      let fn = param ^ "." ^ o.value in
      match (o.arg, value) with
      | None, _ -> Ok { fn; arg = None }
      | Some _, Some _ -> Ok { fn; arg = value }
      | Some _, None ->
          unchecked b id.loc ("a typed " ^ what ^ " without a value"))

let action b = call b ~what:"action" ~param:actions_param b.actions
let guard b = call b ~what:"guard" ~param:guards_param b.guards
let actions b ~value acts = all (List.map (action b ~value) acts)

(* A builder of transitions that knows which choices take the value of the
   signal. *)
type transitions = { b : sm; valued : string list }

(* The entry behaviour of [n], the target at [loc]: the entry actions of each
   state with substates that it passes through, each followed by the actions
   of its initial transition, then the entry actions of the leaf state that
   it ends in, or the function of the choice. *)
let enter t ~value loc n =
  let* steps, final = entered t.b loc n in
  let passed =
    List.concat_map
      (fun ( ((_, st) : _ * Ast.def_state Ast.node),
             (te : Ast.transition_expr Ast.node) ) ->
        Check_env.entry_actions st.data @ te.data.actions)
      steps
  in
  match final with
  | q, Check_env.Choice _ ->
      let* run = actions t.b ~value passed in
      let* arg =
        match (List.mem q t.valued, value) with
        | false, _ -> Ok None
        | true, Some _ -> Ok value
        | true, None ->
            unchecked t.b loc "a choice that needs a value without one"
      in
      Ok { run; goto = Choice { fn = t.b.choice_fn q; arg } }
  | q, Check_env.State leaf ->
      let* run =
        actions t.b ~value (passed @ Check_env.entry_actions leaf.data)
      in
      Ok { run; goto = State (t.b.leaf_ctor q) }

(* The transition [te] from the leaf state or choice [source], written in the
   state [scope]: the exit actions of the states that it leaves, innermost
   first, its actions, the entry actions of the states that it enters around
   its target, outermost first, then the entry behaviour of its target. *)
let external_ t ~value ~source ~scope (te : Ast.transition_expr Ast.node) =
  let qi = te.data.target in
  let* ((q, _) as n) = target t.b ~scope qi in
  let exits, entries = Check_env.crossed t.b.names ~source ~target:q in
  let states f =
    List.concat_map (fun ((_, st) : _ * Ast.def_state Ast.node) -> f st.data)
  in
  let* run =
    actions t.b ~value
      (states Check_env.exit_actions exits
      @ te.data.actions
      @ states Check_env.entry_actions entries)
  in
  let* e = enter t ~value qi.loc n in
  Ok { e with run = run @ e.run }

let choice t (q, (c : Ast.def_choice Ast.node)) =
  let param = if List.mem q t.valued then Some "v" else None in
  let branch =
    external_ t ~value:param ~source:q ~scope:(Check_env.scope_of q)
  in
  let* guard = guard t.b ~value:param c.data.guard in
  let* if_ = branch c.data.if_ in
  let* else_ = branch c.data.else_ in
  Ok { fn = t.b.choice_fn q; param; guard; if_; else_ }

(* The transition [tr] of the state [scope], from the leaf state [source], on
   the signal [s]. *)
let case t ~source s (scope, (tr : Ast.spec_state_transition)) =
  let var = s.var in
  let* guard =
    match tr.guard with
    | None -> Ok None
    | Some g -> Result.map Option.some (guard t.b ~value:var g)
  in
  let* effect_ =
    match tr.action with
    | Ast.Transition te -> external_ t ~value:var ~source ~scope te
    | Ast.Do acts ->
        let* run = actions t.b ~value:var acts in
        Ok { run; goto = Stay }
  in
  Ok { signal = s.ctor; var; guard; effect_ }

(* The transitions of the leaf state [q] on each of [signals] that it
   handles. *)
let leaf_step t signals (q, _) =
  let transitions = Check_env.transitions t.b.names q in
  let* cases =
    all
      (List.filter_map
         (fun s ->
           match
             List.filter
               (fun (_, (tr : Ast.spec_state_transition)) ->
                 tr.signal.data = s.sid.data)
               transitions
           with
           | [] -> None
           | [ tr ] -> Some (case t ~source:q s tr)
           | _ :: (_, tr) :: _ ->
               Some
                 (unchecked t.b tr.signal.loc
                    "a state with two transitions on a signal"))
         signals)
  in
  let n = List.length cases in
  Ok
    {
      state = t.b.leaf_ctor q;
      cases;
      others = n > 0 && n < List.length signals;
    }

let step t signals =
  match signals with
  | [] -> Ok None
  | _ ->
      let* leaves = all (List.map (leaf_step t signals) t.b.leaves) in
      Ok
        (Some
           {
             leaves = List.filter (fun l -> l.cases <> []) leaves;
             catch_all = List.exists (fun l -> l.cases = []) leaves;
           })

(* The initial transition of the state machine: its actions, then the entry
   behaviour of its target. *)
let initial t (def : Ast.def_state_machine) =
  match Check_env.initial_transition (Check_env.root t.b.names) with
  | None -> unchecked t.b def.name.loc "no initial transition"
  | Some te ->
      let qi = te.data.target in
      let* run = actions t.b ~value:None te.data.actions in
      let* n = target t.b ~scope:"" qi in
      let* e = enter t ~value:None qi.loc n in
      Ok { e with run = run @ e.run }

let machine def (d : defs) b =
  let* next =
    all
      (List.map
         (fun c -> Result.map (fun qs -> (fst c, qs)) (next_choices b c))
         b.choices)
  in
  let t = { b; valued = valued b next } in
  let* choices = all (List.map (choice t) b.choices) in
  let* step = step t d.signals in
  let* create = initial t def in
  let params, ctx = functor_params d in
  Ok
    {
      name = b.sm;
      types = List.map (fun td -> td.def) d.typedefs;
      states = List.map (fun (q, _) -> (b.leaf_ctor q, b.leaf_type q)) b.leaves;
      signals = List.map (fun s -> (s.ctor, s.type_)) d.signals;
      module_types =
        module_type actions_type "unit" d.actions
        @ module_type guards_type "bool" d.guards;
      params;
      ctx;
      choices;
      rec_ = List.exists (fun (_, qs) -> qs <> []) next;
      step;
      create;
    }

let v (def : Ast.def_state_machine) =
  match def.members with
  | None -> Ok None
  | Some members -> (
      let d = defs members in
      let b = sm_of def d members in
      match (spelling_errors b d, machine def d b) with
      | [], Ok m -> Ok (Some m)
      | errors, Ok _ -> Error errors
      | errors, Error more -> Error (errors @ more))

(* {1:fmt Formatting} *)

let pp_rhs ppf = function
  | Variant constructors ->
      Fmt.pf ppf "@[<2>Variant@ %a@]" Fmt.Dump.(list string) constructors
  | Record fields ->
      Fmt.pf ppf "@[<2>Record@ %a@]" Fmt.Dump.(list (pair string string)) fields
  | Abbrev typ -> Fmt.pf ppf "@[<2>Abbrev@ %a@]" Fmt.Dump.string typ

let pp_type_def ppf { name; rhs } =
  Fmt.Dump.(
    record
      [
        field "name" (Fun.const name) string; field "rhs" (Fun.const rhs) pp_rhs;
      ])
    ppf ()

let pp_call ppf { fn; arg } =
  Fmt.Dump.(
    record
      [
        field "fn" (Fun.const fn) string;
        field "arg" (Fun.const arg) (option string);
      ])
    ppf ()

let pp_goto ppf = function
  | Stay -> Fmt.string ppf "Stay"
  | State constructor ->
      Fmt.pf ppf "@[<2>State@ %a@]" Fmt.Dump.string constructor
  | Choice call -> Fmt.pf ppf "@[<2>Choice@ %a@]" pp_call call

let pp_effect ppf { run; goto } =
  Fmt.Dump.(
    record
      [
        field "run" (Fun.const run) (list pp_call);
        field "goto" (Fun.const goto) pp_goto;
      ])
    ppf ()

let pp_choice ppf ({ fn; param; guard; if_; else_ } : choice) =
  Fmt.Dump.(
    record
      [
        field "fn" (Fun.const fn) string;
        field "param" (Fun.const param) (option string);
        field "guard" (Fun.const guard) pp_call;
        field "if_" (Fun.const if_) pp_effect;
        field "else_" (Fun.const else_) pp_effect;
      ])
    ppf ()

let pp_case ppf { signal = constructor; var; guard; effect_ } =
  Fmt.Dump.(
    record
      [
        field "signal" (Fun.const constructor) string;
        field "var" (Fun.const var) (option string);
        field "guard" (Fun.const guard) (option pp_call);
        field "effect_" (Fun.const effect_) pp_effect;
      ])
    ppf ()

let pp_leaf_step ppf { state; cases; others } =
  Fmt.Dump.(
    record
      [
        field "state" (Fun.const state) string;
        field "cases" (Fun.const cases) (list pp_case);
        field "others" (Fun.const others) Fmt.bool;
      ])
    ppf ()

let pp_step ppf { leaves; catch_all } =
  Fmt.Dump.(
    record
      [
        field "leaves" (Fun.const leaves) (list pp_leaf_step);
        field "catch_all" (Fun.const catch_all) Fmt.bool;
      ])
    ppf ()

let pp ppf
    {
      name;
      types;
      states;
      signals;
      module_types;
      params;
      ctx;
      choices;
      rec_;
      step;
      create;
    } =
  Fmt.Dump.(
    record
      [
        field "name" (Fun.const name) string;
        field "types" (Fun.const types) (list pp_type_def);
        field "states" (Fun.const states) (list (pair string string));
        field "signals" (Fun.const signals) (list (pair string (option string)));
        field "module_types" (Fun.const module_types)
          (list (pair string (list (pair string string))));
        field "params" (Fun.const params) (list (pair string string));
        field "ctx" (Fun.const ctx) (option string);
        field "choices" (Fun.const choices) (list pp_choice);
        field "rec_" (Fun.const rec_) Fmt.bool;
        field "step" (Fun.const step) (option pp_step);
        field "create" (Fun.const create) pp_effect;
      ])
    ppf ()
