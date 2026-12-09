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

(* The definitions of a state machine body that its code reads: its actions,
   guards and signals, each with its name and the type of its value, and its
   type definitions, each with its name. *)
type defs = {
  actions : (string * Ast.type_name Ast.node option) list;
  guards : (string * Ast.type_name Ast.node option) list;
  signals : (string * Ast.type_name Ast.node option) list;
  type_defs : (Ast.ident Ast.node * rhs) list;
}

let ocaml_type (tn : Ast.type_name Ast.node) = ocaml_type_of_fpp_type tn.data

let type_def : Ast.state_machine_member -> _ = function
  | Def_enum e ->
      Some
        ( e.name,
          Variant
            (List.map
               (fun ann ->
                 let (c : Ast.def_enum_constant) =
                   (Ast.unannotate ann).Ast.data
                 in
                 enum_constructor c.name.data)
               e.constants) )
  | Def_struct s ->
      Some
        ( s.name,
          Record
            (List.map
               (fun ann ->
                 let (m : Ast.struct_type_member) =
                   (Ast.unannotate ann).Ast.data
                 in
                 let t = ocaml_type m.type_ in
                 ( value [ m.name.data ],
                   match m.size with None -> t | Some _ -> t ^ " array" ))
               s.members) )
  | Def_array a -> Some (a.name, Abbrev (ocaml_type a.elt_type ^ " array"))
  | Def_alias_type a -> Some (a.name, Abbrev (ocaml_type a.type_))
  | _ -> None

let defs members =
  let empty = { actions = []; guards = []; signals = []; type_defs = [] } in
  List.fold_right
    (fun ann d ->
      match (Ast.unannotate ann).Ast.data with
      | Ast.Def_action a ->
          { d with actions = (a.name.data, a.type_) :: d.actions }
      | Def_guard g -> { d with guards = (g.name.data, g.type_) :: d.guards }
      | Def_signal s -> { d with signals = (s.name.data, s.type_) :: d.signals }
      | m -> (
          match type_def m with
          | Some td -> { d with type_defs = td :: d.type_defs }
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

(* The module type [name] of the values [defs], each a function of the
   context and of its value, if any, that returns [result]. *)
let module_type name result defs =
  match defs with
  | [] -> []
  | _ ->
      [
        ( name,
          List.map
            (fun (n, type_) ->
              let arg = Option.to_list (Option.map ocaml_type type_) in
              (value [ n ], String.concat " -> " (("ctx" :: arg) @ [ result ])))
            defs );
      ]

(* A state machine as its builder sees it: its name, its state tree, its leaf
   states and choices, each with its OCaml names, and whether each action and
   guard takes a value. *)
type sm = {
  sm : string;
  names : Check_env.sm_names;
  leaves : (string * Ast.def_state Ast.node) list;
  choices : (string * Ast.def_choice Ast.node) list;
  leaf_ctor : string -> string;
  leaf_type : string -> string;
  choice_fn : string -> string;
  typed_action : string -> bool;
  typed_guard : string -> bool;
}

let sm_of (def : Ast.def_state_machine) d members =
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
  let typed defs n =
    match List.assoc_opt n defs with Some (Some _) -> true | _ -> false
  in
  {
    sm = def.name.data;
    names;
    leaves;
    choices;
    leaf_ctor = (fun q -> module_ (leaf_parts q));
    leaf_type = (fun q -> value (leaf_parts q));
    choice_fn = (fun q -> value ("enter" :: choice_parts q));
    typed_action = typed d.actions;
    typed_guard = typed d.guards;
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

(* The errors of the OCaml names of the leaf states, choices and types
   [type_defs] of [b]. *)
let spelling_errors b type_defs =
  let scope = [ (`State_machine, b.sm) ] in
  let leaf f (q, (st : Ast.def_state Ast.node)) =
    (Fmt.str "state '%s'" q, st.data.name, f q)
  in
  let ctors = List.map (leaf b.leaf_ctor) b.leaves in
  let types =
    List.map (leaf b.leaf_type) b.leaves
    @ List.map
        (fun ((id : Ast.ident Ast.node), _) ->
          (Fmt.str "type '%s'" id.data, id, value [ id.data ]))
        type_defs
  in
  let fns =
    List.map
      (fun (q, (c : Ast.def_choice Ast.node)) ->
        (Fmt.str "choice '%s'" q, c.data.name, b.choice_fn q))
      b.choices
  in
  List.filter_map (not_constructor ~scope) ctors
  @ clashes ~scope "constructor" ctors
  @ clashes ~scope ~taken:generated_types "type name" types
  @ clashes ~scope "function" fns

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
  let local (_, (c : Ast.def_choice Ast.node)) =
    b.typed_guard c.data.guard.data
    || List.exists
         (fun (a : Ast.ident Ast.node) -> b.typed_action a.data)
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

(* The call of the action or guard [id] of [fn], which takes the value
   [value] of the signal when [typed]. *)
let call b ~what ~typed ~value fn (id : Ast.ident Ast.node) =
  match (typed, value) with
  | false, _ -> Ok { fn; arg = None }
  | true, Some _ -> Ok { fn; arg = value }
  | true, None -> unchecked b id.loc ("a typed " ^ what ^ " without a value")

let action b ~value (a : Ast.ident Ast.node) =
  call b ~what:"action" ~typed:(b.typed_action a.data) ~value
    (actions_param ^ "." ^ Gen_ml_names.value [ a.data ])
    a

let guard b ~value (g : Ast.ident Ast.node) =
  call b ~what:"guard" ~typed:(b.typed_guard g.data) ~value
    (guards_param ^ "." ^ Gen_ml_names.value [ g.data ])
    g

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
   the signal [s] whose value is [var]. *)
let case t ~source (s, type_) (scope, (tr : Ast.spec_state_transition)) =
  let var = Option.map (fun _ -> value [ s ]) type_ in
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
  Ok { signal = module_ [ s ]; var; guard; effect_ }

(* The transitions of the leaf state [q] on each of [signals] that it
   handles. *)
let leaf_step t signals (q, _) =
  let transitions = Check_env.transitions t.b.names q in
  let* cases =
    all
      (List.filter_map
         (fun ((s, _) as signal) ->
           match
             List.filter
               (fun (_, (tr : Ast.spec_state_transition)) -> tr.signal.data = s)
               transitions
           with
           | [] -> None
           | [ tr ] -> Some (case t ~source:q signal tr)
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

let machine def d b =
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
      types =
        List.map
          (fun ((id : Ast.ident Ast.node), rhs) ->
            { name = value [ id.data ]; rhs })
          d.type_defs;
      states = List.map (fun (q, _) -> (b.leaf_ctor q, b.leaf_type q)) b.leaves;
      signals =
        List.map
          (fun (s, type_) -> (module_ [ s ], Option.map ocaml_type type_))
          d.signals;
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
      match (spelling_errors b d.type_defs, machine def d b) with
      | [], Ok m -> Ok (Some m)
      | errors, Ok _ -> Error errors
      | errors, Error more -> Error (errors @ more))
