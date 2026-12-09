let pf = Fmt.pf

type target = Unix | MacOS | Xen | Qubes | Hvt | Spt | Virtio | Muen | Genode

(* Each target with its names, the first one canonical. *)
let target_names =
  [
    (Unix, [ "unix" ]);
    (MacOS, [ "macosx"; "macos" ]);
    (Xen, [ "xen" ]);
    (Qubes, [ "qubes" ]);
    (Hvt, [ "hvt" ]);
    (Spt, [ "spt" ]);
    (Virtio, [ "virtio" ]);
    (Muen, [ "muen" ]);
    (Genode, [ "genode" ]);
  ]

let targets = List.map fst target_names

let target_of_string s =
  let s = String.lowercase_ascii s in
  List.find_map
    (fun (t, names) -> if List.mem s names then Some t else None)
    target_names

let string_of_target t = List.hd (List.assoc t target_names)
let module_name name = Gen_ml_names.module_ [ name ]

let os_module_of_target = function
  | Unix | MacOS -> "Unix_os"
  | Xen | Qubes -> "Xen_os"
  | Hvt | Spt | Virtio | Muen | Genode -> "Solo5_os"

let errors = Gen_ml_sm.errors
let pp = Gen_ml_sm.pp

type topologies = Gen_ml_topology.t
type topology = Gen_ml_topology.topology

let topologies = Gen_ml_topology.v
let topology_list = Gen_ml_topology.topologies
let topology_name = Gen_ml_topology.name
let pp_parameters = Gen_ml_topology.pp_parameters
let pp_topology = Gen_ml_topology.pp_topology

let topology_active_instance_names =
  Gen_ml_topology.topology_active_instance_names

let has_module_types = Gen_ml_topology.has_module_types
let pp_module_types = Gen_ml_topology.pp_module_types
let pp_mli_module_types = Gen_ml_topology.pp_mli_module_types
let pp_topology_mli = Gen_ml_topology.pp_topology_mli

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
