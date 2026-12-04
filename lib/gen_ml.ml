(* FPP to OCaml code generation: target platforms, program entry points, and
   re-exports of the state machine and topology generators. *)

let pf = Fmt.pf

(* ── Target platform ──────────────────────────────────────────────── *)

type target = Unix | MacOS | Xen | Qubes | Hvt | Spt | Virtio | Muen | Genode

let target_of_string s =
  match String.lowercase_ascii s with
  | "unix" -> Some Unix
  | "macosx" | "macos" -> Some MacOS
  | "xen" -> Some Xen
  | "qubes" -> Some Qubes
  | "hvt" -> Some Hvt
  | "spt" -> Some Spt
  | "virtio" -> Some Virtio
  | "muen" -> Some Muen
  | "genode" -> Some Genode
  | _ -> None

let os_module_of_target = function
  | Unix | MacOS -> "Unix_os"
  | Xen | Qubes -> "Xen_os"
  | Hvt | Spt | Virtio | Muen | Genode -> "Solo5_os"

(* ── State machines ───────────────────────────────────────────────── *)

let pp = Gen_ml_sm.pp

(* ── Topologies ───────────────────────────────────────────────────── *)

let pp_topology = Gen_ml_topology.pp_topology
let topology_has_output = Gen_ml_topology.topology_has_output
let topology_is_fully_bound = Gen_ml_topology.topology_is_fully_bound
let topology_connect_names = Gen_ml_topology.topology_connect_names

let topology_active_instance_names =
  Gen_ml_topology.topology_active_instance_names

let pp_topology_module_types = Gen_ml_topology.pp_topology_module_types
let pp_topology_mli = Gen_ml_topology.pp_topology_mli
let collect_topologies = Gen_ml_topology.collect_topologies
let flatten_topology = Gen_ml_topology.flatten_topology
let resolve_topology_instances = Gen_ml_topology.resolve_topology_instances
let collect_direct_connections = Gen_ml_topology.collect_direct_connections
let all_connections = Gen_ml_topology.all_connections
let pid_inst_name = Gen_ml_topology.pid_inst_name

(* ── Entry points ─────────────────────────────────────────────────── *)

(** Emit a [let () = Lwt_main.run (...)] entry point. Each element is
    [(topo_module_name, func_name)] where [func_name] is a lazy group binding.
    Uses [@.] (print_newline) instead of [@,] because this is called outside any
    formatting box. *)
let pp_main_entry_multi ppf topos =
  let wrap = List.length topos > 1 in
  match topos with
  | [] -> ()
  | [ (_, func_name) ] ->
      pf ppf "let () =@.  Lwt_main.run (Lazy.force %s |> Lwt.map ignore)@."
        func_name
  | _ ->
      pf ppf "let () =@.  Lwt_main.run begin@.";
      pf ppf "    let open Lwt.Syntax in@.";
      List.iter
        (fun (topo_name, func_name) ->
          let var = Gen_ml_names.snake_of_camel topo_name in
          let prefix = if wrap then topo_name ^ "." else "" in
          pf ppf "    let* _%s = Lazy.force %s%s in@." var prefix func_name)
        topos;
      pf ppf "    Lwt.return ()@.";
      pf ppf "  end@."

(** Emit a Mirage_runtime-based entry point that registers cmdliner arguments,
    parses [Mirage_bootvar.argv], initialises RNG and logging, calls the last
    group function, and runs via [Unix_os.Main.run]. Each element of [names] is
    [(func_name, func_name)]. *)
let pp_entry_point ppf ~target ~topo_name names =
  match names with
  | [] -> ()
  | _ ->
      let os = os_module_of_target target in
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
        "    let* () = Lwt.return (Mirage_runtime.(with_argv (runtime_args ()) \
         %S (Mirage_bootvar.argv ()))) in@."
        topo_name;
      pf ppf "    let _ = cmdliner_stdlib_key () in@.";
      pf ppf
        "    let* () = Mirage_sleep.ns (Duration.of_sec \
         (mirage_runtime_delay_key ())) in@.";
      pf ppf "    let reporter = Mirage_logs.create () in@.";
      pf ppf
        "    Mirage_runtime.set_level ~default:(Some Logs.Info) \
         (mirage_runtime_logs_key ());@.";
      pf ppf "    Logs.set_reporter reporter;@.";
      pf ppf
        "    let* _ = Mirage_crypto_rng_mirage.initialize (module \
         Mirage_crypto_rng.Fortuna) in@.";
      pf ppf "    Mirage_runtime.set_name %S;@." topo_name;
      let last_func = fst (List.nth names (List.length names - 1)) in
      pf ppf "    let* _ = Lazy.force %s in@." last_func;
      pf ppf "    Lwt.return ()@.";
      pf ppf "  in@.";
      pf ppf "  %s.Main.run t; exit 0@." os
