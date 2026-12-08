(** Upstream semantic check tests.

    Runs the checker against ALL upstream fpp-check test files. Files with "ok"
    in the name must produce no errors; all others must produce at least one
    error whose message matches the expected pattern for that folder/file. Test
    failures indicate missing check implementations. *)

(* ── Upstream directory discovery ──────────────────────────────────── *)

let upstream_dir =
  let dir = Filename.dirname Sys.executable_name in
  let candidates =
    [ Filename.concat dir "upstream"; "test/upstream"; "upstream" ]
  in
  List.find_opt (fun d -> Sys.file_exists d && Sys.is_directory d) candidates
  |> Option.value ~default:"upstream"

(** Directories from fpp-check test suite. Excludes codegen/ (code generation
    tests) and syntax/ (parser tests), which are handled by {!Test_fpp}. *)
let check_dirs =
  [
    "array";
    "command";
    "component";
    "component_instance_def";
    "connection_direct";
    "connection_pattern";
    "constant";
    "container";
    "cycle";
    "enum";
    "event";
    "expr";
    "instance_spec";
    "interface";
    "internal_port";
    "invalid_symbols";
    "param";
    "port";
    "port_instance";
    "port_matching";
    "port_numbering";
    "record";
    "redef";
    "spec_init";
    "spec_loc";
    "state_machine";
    "state_machine_instance";
    "struct";
    "template";
    "tlm_channel";
    "tlm_packets";
    "top_import";
    "type";
    "unconnected";
  ]

(* ── File classification ───────────────────────────────────────────── *)

(** Files that should pass but do not follow the _ok naming convention. *)
let extra_pass =
  [
    "enum/explicit.fpp";
    "enum/implied.fpp";
    "state_machine/choice_f32_f64.fpp";
    "state_machine/choice_i16_i32.fpp";
    "state_machine/choice_u32_none.fpp";
    "state_machine/external_state_machine.fpp";
    "tlm_packets/instances.fpp";
    "array/large_size.fpp";
    "top_import/basic.fpp";
    "port_instance/async_input_active.fpp";
    "array/format_numeric.fpp";
    "struct/format_numeric.fpp";
    "struct/format_alias_numeric.fpp";
    "component_instance_def/active_no_priority.fpp";
    "component_instance_def/active_no_stack_size.fpp";
    "component_instance_def/large_int.fpp";
    "component_instance_def/two_empty_ranges.fpp";
    "port_instance/async_input_ref_params.fpp";
    "port_instance/async_product_recv_active.fpp";
    "state_machine_instance/inside_active.fpp";
    "state_machine_instance/outside_active.fpp";
    "top_import/instance_public.fpp";
    "unconnected/basic.fpp";
    "unconnected/internal.fpp";
    "port_matching/template_matched_remote_arg.fpp";
    "port_matching/template_unmatched.fpp";
    "port_matching/template_unmatched_remote_arg.fpp";
    "template/basic_constant.fpp";
    "template/chained_constants.fpp";
    "template/constant_param_array_promote.fpp";
    "template/constant_with_default.fpp";
    "template/interfaces.fpp";
    "template/interfaces_basic.fpp";
    "template/interfaces_valid_port_instance_name_aliased.fpp";
    "template/state_machine_enum.fpp";
    "template/struct_parameter_anon_array_promote.fpp";
    "template/struct_parameter_concat_primitives_promote.fpp";
    "template/types.fpp";
  ]

let is_ok_file ~dir name =
  let rel = dir ^ "/" ^ name in
  name = "ok.fpp"
  || Filename.check_suffix name "_ok.fpp"
  || List.mem rel extra_pass

(* ── Expected error patterns ───────────────────────────────────────── *)

(** Expected error message substrings per test file. When defined, at least one
    produced error must contain one of the listed substrings. This prevents
    false passes where an unrelated check (e.g. instance-not-in-topology) masks
    a missing check. Files not listed here use the default behaviour: any error
    suffices. *)
let expected_error_patterns =
  [
    (* connection_direct: each file tests a specific connection property *)
    ("connection_direct/invalid_directions.fpp", [ "direction" ]);
    ("connection_direct/internal_port.fpp", [ "internal" ]);
    ( "connection_direct/invalid_port_instance.fpp",
      [ "no port"; "has no port"; "undefined port" ] );
    ( "connection_direct/invalid_port_number.fpp",
      [ "port number"; "index"; "out of range"; "exceeds port size" ] );
    (* data products: the rule of fpp-check, one message per missing piece *)
    ("container/missing_ports.fpp", [ "no product get or request port" ]);
    ("container/missing_product_recv_port.fpp", [ "no product recv port" ]);
    ("container/missing_product_send_port.fpp", [ "no product send port" ]);
    ("container/missing_record.fpp", [ "containers but no records" ]);
    ("record/missing_container.fpp", [ "records but no containers" ]);
    ("record/missing_ports.fpp", [ "no product get or request port" ]);
    ("record/missing_product_recv_port.fpp", [ "no product recv port" ]);
    ("record/missing_product_send_port.fpp", [ "no product send port" ]);
    ( "tlm_packets/not_deployment_topology.fpp",
      [ "only a deployment topology may specify a telemetry packet set" ] );
    (* an absolute name skips the definition that shadows it *)
    ("connection_direct/shadowed_instance_error.fpp", [ "port type mismatch" ]);
    ("enum/default_shadowed_error.fpp", [ "enum default" ]);
    ("state_machine/shadowed_state_error.fpp", [ "is not local" ]);
    (* a relative name finds the definition that shadows the outer one *)
    ("component/shadowed_type_error.fpp", [ "dependency cycle" ]);
    ("component_instance_def/shadowed_error.fpp", [ "requires queue size" ]);
    ("state_machine/types_shadowed_error.fpp", [ "dependency cycle" ]);
    ("instance_spec/shadowed_error.fpp", [ "not a qualifier" ]);
    ("constant/shadowed_error.fpp", [ "common type of bool and Integer" ]);
    ( "component/shadowed_constant_error.fpp",
      [ "common type of bool and Integer" ] );
    ( "state_machine/constants_shadowed_error.fpp",
      [ "common type of bool and Integer" ] );
    ("array/default_shadowed_error.fpp", [ "to array A" ]);
    ("struct/default_shadowed_error.fpp", [ "{ x: bool } to struct S" ]);
    ( "top_import/deployment_topology.fpp",
      [ "use of deployment topology is not allowed here" ] );
    (* templates: the rule that each file tests *)
    ( "template/interfaces_topology_arg_deployment.fpp",
      [ "use of deployment topology is not allowed here" ] );
    ("template/interfaces_arg_missing_port.fpp", [ "is missing" ]);
    ("template/interfaces_arg_bad_signature.fpp", [ "does not match" ]);
    ( "template/interfaces_invalid_port_instance.fpp",
      [ "is not a port instance of interface" ] );
    ( "template/param_conflict_body_def.fpp",
      [ "conflicts with a definition in the template body" ] );
    ( "template/param_conflict_same_name_group.fpp",
      [ "duplicate template parameter" ] );
    ("template/struct_parameter_bad_arg.fpp", [ "to struct S" ]);
    ("template/nested_expand.fpp", [ "cannot be nested" ]);
    ("template/nested_template_def.fpp", [ "cannot be nested" ]);
    ( "spec_loc/template_body_inconsistent_path_error.fpp",
      [ "inconsistent location path" ] );
    ("spec_loc/template_path_error.fpp", [ "does not match source file" ]);
    ("port_matching/template_missing_connection.fpp", [ "match" ]);
  ]

(* ── Check runner ──────────────────────────────────────────────────── *)

let all_errors_config =
  Fpp.Check.config ~warning_spec:[ Fpp.Check.Enable_all ]
    ~error_spec:[ Fpp.Check.Enable_all ]

let diags_of_file ?(config = Fpp.Check.default) path =
  match Fpp.parse_file path with
  | tu -> Fpp.Check.run config tu
  | exception Fpp.Parse_error _ -> []
  | exception Fpp.Lexer_error _ -> []

let errors_of_file ?config path =
  diags_of_file ?config path
  |> List.filter (fun (d : Fpp.Check.diagnostic) -> d.severity = `Error)

let test_pass abs_path () =
  let errs = errors_of_file abs_path in
  if errs <> [] then
    Alcotest.failf "expected no errors, got: [%s]"
      (Test_helpers.format_diags errs)

let test_fail ~rel abs_path () =
  let diags = diags_of_file ~config:all_errors_config abs_path in
  if diags = [] then Alcotest.fail "expected check diagnostics but got none"
  else
    match List.assoc_opt rel expected_error_patterns with
    | None -> ()
    | Some patterns ->
        let has_match =
          List.exists
            (fun (d : Fpp.Check.diagnostic) ->
              List.exists
                (fun pat -> Test_helpers.msg_contains ~substr:pat d.msg)
                patterns)
            diags
        in
        if not has_match then
          Alcotest.failf
            "diagnostics found but none match expected patterns [%s]: %s"
            (String.concat "; " patterns)
            (Test_helpers.format_diags diags)

(* ── Suite construction ────────────────────────────────────────────── *)

let discover_tests () =
  List.concat_map
    (fun dir ->
      let dir_path = Filename.concat upstream_dir dir in
      if not (Sys.file_exists dir_path && Sys.is_directory dir_path) then []
      else
        Sys.readdir dir_path |> Array.to_list |> List.sort String.compare
        |> List.filter_map (fun name ->
            if not (Filename.check_suffix name ".fpp") then None
            else
              let abs_path = Filename.concat dir_path name in
              let rel = dir ^ "/" ^ name in
              if is_ok_file ~dir name then
                Some
                  (Alcotest.test_case ("pass/" ^ rel) `Quick
                     (test_pass abs_path))
              else
                Some
                  (Alcotest.test_case ("fail/" ^ rel) `Quick
                     (test_fail ~rel abs_path))))
    check_dirs

let suite = ("check", discover_tests ())
