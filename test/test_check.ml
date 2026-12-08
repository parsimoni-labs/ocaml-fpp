(** Conformance with the upstream fpp-check tests vendored under
    [upstream/fpp-check] by [scripts/sync_upstream.ml].

    Each directory with a [tests.sh] holds the tests that file lists. Test [t]
    checks [t.fpp], and [t.ref.txt] is what fpp-check prints on it: nothing when
    it accepts the input, an error otherwise. ofpp agrees with an empty
    [t.ref.txt] when it reports no error, and with an error when one of its
    errors is on a line that [t.ref.txt] points at; warnings do not count. A
    test that ofpp gets wrong must be in {!expected_failures}, and a test listed
    there must still disagree. *)

let upstream_dir =
  let dir = Filename.dirname Sys.executable_name in
  let candidates =
    [ Filename.concat dir "upstream"; "test/upstream"; "upstream" ]
  in
  List.find_opt (fun d -> Sys.file_exists d && Sys.is_directory d) candidates
  |> Option.value ~default:"upstream"

let root = Filename.concat upstream_dir "fpp-check"

(* ── How upstream runs a test ─────────────────────────────────────── *)

(** The directories whose [run.sh] changes how fpp-check runs their tests, and
    the files each test checks before its own. A directory with a [run.sh] that
    is not listed here fails the suite. *)
let run_sh =
  [
    (* [ok] checks fpp-syntax/test/state-machine.fpp, vendored as ok.fpp. *)
    ("state_machine", []);
    (* Some tests also diff the -u report of unconnected ports, which is not
       compared: ofpp reports unconnected input ports as warnings. *)
    ("template", []);
    ("unconnected", []);
    ("tlm_packets", [ "instances.fpp" ]);
  ]

(* ── Expected failures ────────────────────────────────────────────── *)

let shift = "numeric shift operators not parsed"
let implements = "topology implements clause not parsed"
let framework = "framework definition rules not checked"
let size_store = "implied use of FwSizeStoreType not checked"
let string_size = "implied use of FW_FIXED_LENGTH_STRING_SIZE not checked"
let queue_size = "active instance with no queue size only warned about"
let concat = "string concatenation not supported"
let implicit_id = "duplicate implicit ID not detected"
let prm_opcode = "param set and save opcodes not checked for duplicates"
let prm_name = "clash with implied param SET or SAVE command not detected"
let ref_params = "ref parameters of commands and events not rejected"
let throttle = "event throttle values not range-checked"
let format = "format string not checked against the type"
let displayable = "event and param types not checked for displayability"
let elsewhere = "error reported at another line"

(** The tests ofpp gets wrong, with the reason. *)
let expected_failures =
  [
    (* ofpp cannot parse the input *)
    ("numeric_shift/shift_amount_too_large_error", shift);
    ("numeric_shift/shift_boolean_value_error", shift);
    ("numeric_shift/shift_float_amount_error", shift);
    ("numeric_shift/shift_float_value_error", shift);
    ("numeric_shift/shift_invalid_type_error", shift);
    ("numeric_shift/shift_negative_amount_error", shift);
    ("numeric_shift/shift_negative_rshift_error", shift);
    ("numeric_shift/shift_ok", shift);
    ("spec_loc/system_ok", "location specifier of a system not parsed");
    ("spec_loc/system_path_error", "location specifier of a system not parsed");
    ("top_ports/implements", implements);
    ("top_ports/implements_port_mismatch_1", implements);
    ("top_ports/implements_port_mismatch_2", implements);
    ("top_ports/implements_port_missing", implements);
    (* ofpp accepts the input *)
    ("framework_defs/dp_state_not_enum", framework);
    ("framework_defs/fw_assert_arg_type_not_integer", framework);
    ("framework_defs/fw_event_id_type_not_alias_type", framework);
    ("framework_defs/fw_index_type_not_signed", framework);
    ("framework_defs/fw_log_string_max_size_not_integer", framework);
    ("framework_defs/fw_obj_simple_reg_buff_size_not_integer", framework);
    ("framework_defs/fw_opcode_type_not_alias_type", framework);
    ("framework_defs/fw_size_type_not_unsigned", framework);
    ("framework_defs/invalid_nonnegative_integer_constant", framework);
    ("framework_defs/invalid_positive_integer_constant", framework);
    ("framework_defs/invalid_string_size", framework);
    ("framework_defs/proc_type_not_module_qualified", framework);
    ("framework_defs/user_data_size_not_integer", framework);
    ("framework_defs/user_data_size_not_module_qualified", framework);
    ("expr/sizeof_string_fw_store_type_not_defined", size_store);
    ("template/type_arg_string", size_store);
    ("template/type_param_implied_use", size_store);
    ("type/string_missing_fw_size_store_type", size_store);
    ("type/string_size_type_shadowed", size_store);
    ("type/string_length_shadowed", string_size);
    ("type/string_missing_default_size_constant", string_size);
    ("cycle/sizeof_string_1", "cycle through an implied string size missed");
    ("cycle/sizeof_string_2", "cycle through an implied string size missed");
    ("component_instance_def/active_no_queue_size", queue_size);
    ("component_instance_def/shadowed_error", queue_size);
    ("expr/string_concat_error", concat);
    ("expr/string_concat_ok", concat);
    ( "component_instance_def/conflicting_ids_record",
      "ID range of an instance ignores product record IDs" );
    ("expr/sizeof_not_displayable", "sizeof of a type of unknown size accepted");
    ( "port_instance/shadowed_time_get",
      "implied use of Fw.Time not resolved from the root" );
    ("state_machine/redef/state_enum", "implied State enum not a symbol");
    ("system/duplicate", "second system definition not rejected");
    ( "template/constant_param_array_promote_bad_subscript",
      "subscript of a promoted array not range-checked" );
    ("top_ports/internal_port", "topology port to an internal port accepted");
    (* ofpp only reports errors that fpp-check does not point at *)
    ("command/duplicate_opcode_implicit", implicit_id);
    ("container/duplicate_id_implicit", implicit_id);
    ("event/duplicate_id_implicit", implicit_id);
    ("param/duplicate_id_implicit", implicit_id);
    ("record/duplicate_id_implicit", implicit_id);
    ("tlm_channel/duplicate_id_implicit", implicit_id);
    ("param/duplicate_save_opcode_explicit", prm_opcode);
    ("param/duplicate_save_opcode_implicit", prm_opcode);
    ("param/duplicate_set_opcode_explicit", prm_opcode);
    ("param/duplicate_set_opcode_implicit", prm_opcode);
    ("command/duplicate_name_param_save", prm_name);
    ("command/duplicate_name_param_set", prm_name);
    ("command/ref_params", ref_params);
    ("event/ref_params", ref_params);
    ("event/bad_throttle_interval_extra_member", throttle);
    ("event/bad_throttle_interval_seconds", throttle);
    ("event/bad_throttle_interval_useconds", throttle);
    ("event/bad_throttle_seconds", throttle);
    ("event/throttle_too_large", throttle);
    ("event/format_alias_not_numeric", format);
    ("event/format_not_numeric", format);
    ("tlm_channel/format_alias_not_numeric", format);
    ("tlm_channel/format_missing_repl", format);
    ("tlm_channel/format_not_numeric", format);
    ("tlm_channel/format_too_many_repls", format);
    ("event/not_displayable", displayable);
    ("param/not_displayable", displayable);
    ("tlm_channel/bad_limit_type", "limit not converted to the channel type");
    ("tlm_channel/duplicate_limit_high", "duplicate limit not detected");
    ("tlm_channel/duplicate_limit_low", "duplicate limit not detected");
    ("param/bad_default", "default not converted to the param type");
    ("container/priority_negative", "container priority not range-checked");
    ("enum/undef_constant_2", "use of an undefined enum constant not reported");
    (* ofpp reports the error at a line fpp-check does not point at *)
    ("component_instance_def/queued_cpu", elsewhere);
    ("component_instance_def/queued_priority", elsewhere);
    ("component_instance_def/queued_stack_size", elsewhere);
    ("container/missing_record", elsewhere);
    ("event/zero_throttle_count", elsewhere);
    ("port_matching/missing_connection", elsewhere);
    ("port_matching/template_missing_connection", elsewhere);
    ( "port_numbering/implicit_duplicate_connection_at_matched_output_port",
      elsewhere );
    ("port_numbering/missing_connection", elsewhere);
    ("port_numbering/template_too_many_output_ports", elsewhere);
    ("port_numbering/too_many_output_ports", elsewhere);
    ("record/missing_container", elsewhere);
    ("state_machine/initial_transitions/sm_multiple_transitions", elsewhere);
    ("state_machine/initial_transitions/state_multiple_transitions", elsewhere);
    ("top_ports/interface_instance_not_member", elsewhere);
  ]

(* ── Running ofpp ─────────────────────────────────────────────────── *)

(* The errors of fpp-check, without the analyses of ofpp. *)
let config =
  Fpp.Check.config ~warning_spec:[ Fpp.Check.Disable_all ] ~error_spec:[]

type error = { file : string; line : int; text : string }

(* The errors of ofpp on [files], checked together as [ofpp check] does, or
   the parse error that stops it. *)
let errors files =
  match List.map (Fpp.parse_file ~includes:true) files with
  | tus ->
      let tu_members =
        List.concat_map
          (fun (tu : Fpp.Ast.translation_unit) -> tu.tu_members)
          tus
      in
      Fpp.Check.run config { Fpp.Ast.tu_members }
      |> List.filter_map (fun (d : Fpp.Check.diagnostic) ->
          if d.severity = `Error then
            Some
              {
                file = d.loc.file;
                line = d.loc.line;
                text = Fmt.str "%a" Fpp.Check.pp_diagnostic d;
              }
          else None)
      |> Result.ok
  | exception Fpp.Parse_error e -> Error e

(* ── Discovery ────────────────────────────────────────────────────── *)

type test = { name : string; files : string list; ref_txt : string }

let read path = In_channel.with_open_bin path In_channel.input_all

(* The tests of [tests.sh]: the words between the quotes of [tests="..."]. *)
let names tests_sh =
  match String.split_on_char '"' (read tests_sh) with
  | _ :: names :: _ ->
      String.split_on_char '\n' names
      |> List.map String.trim
      |> List.filter (( <> ) "")
  | _ -> Fmt.failwith "%s: no tests=\"...\"" tests_sh

let rec dirs rel =
  Sys.readdir (Filename.concat root rel)
  |> Array.to_list |> List.sort String.compare
  |> List.concat_map (fun name ->
      let rel = if rel = "" then name else rel ^ "/" ^ name in
      if Sys.is_directory (Filename.concat root rel) then rel :: dirs rel
      else [])

let tests () =
  List.concat_map
    (fun dir ->
      let file name = Filename.concat (Filename.concat root dir) name in
      if not (Sys.file_exists (file "tests.sh")) then []
      else
        let before =
          match List.assoc_opt dir run_sh with
          | Some before -> before
          | None when Sys.file_exists (file "run.sh") ->
              Fmt.failwith "%s/run.sh: not in Test_check.run_sh" dir
          | None -> []
        in
        List.map
          (fun t ->
            {
              name = dir ^ "/" ^ t;
              files = List.map file (before @ [ t ^ ".fpp" ]);
              ref_txt = read (file (t ^ ".ref.txt"));
            })
          (names (file "tests.sh")))
    (dirs "")

(* ── Verdict ──────────────────────────────────────────────────────── *)

(* The lines that fpp-check output points at, as file base names and line
   numbers: those of [path.fpp:line.col] anywhere in the text. *)
let ref_lines ref_txt =
  String.split_on_char '\n' ref_txt
  |> List.concat_map (String.split_on_char ' ')
  |> List.filter_map (fun word ->
      match String.rindex_opt word ':' with
      | None -> None
      | Some i -> (
          let path = String.sub word 0 i in
          let pos = String.sub word (i + 1) (String.length word - i - 1) in
          match String.split_on_char '.' pos with
          | [ line; _ ]
            when Filename.check_suffix path ".fpp"
                 || Filename.check_suffix path ".fppi" ->
              Option.map
                (fun line -> (Filename.basename path, line))
                (int_of_string_opt line)
          | _ -> None))

let texts errs = String.concat "\n" (List.map (fun e -> e.text) errs)

(* [None] when ofpp agrees with fpp-check on [t], or why it does not. Every
   input of the fpp-check tests parses, so a parse error never agrees. *)
let disagreement t =
  match (t.ref_txt, errors t.files) with
  | _, Error e -> Fmt.kstr Option.some "ofpp cannot parse it: %a" Fpp.pp_error e
  | "", Ok [] -> None
  | "", Ok errs -> Some ("fpp-check accepts it; ofpp reports\n" ^ texts errs)
  | _, Ok [] -> Some ("ofpp accepts it; fpp-check reports\n" ^ t.ref_txt)
  | _, Ok errs ->
      let lines = ref_lines t.ref_txt in
      let at e = List.mem (Filename.basename e.file, e.line) lines in
      if lines = [] || List.exists at errs then None
      else
        Fmt.kstr Option.some
          "no error of ofpp is at a line of fpp-check:\n%s\nofpp:\n%s" t.ref_txt
          (texts errs)

let test_case t =
  Alcotest.test_case t.name `Quick (fun () ->
      match (disagreement t, List.assoc_opt t.name expected_failures) with
      | None, None | Some _, Some _ -> ()
      | Some why, None -> Alcotest.failf "%s: %s" t.name why
      | None, Some reason ->
          Alcotest.failf
            "%s agrees with fpp-check: remove it from expected_failures (%s)"
            t.name reason)

let test_expected_failures tests () =
  List.iter
    (fun (name, _) ->
      if not (List.exists (fun t -> t.name = name) tests) then
        Alcotest.failf "expected_failures: %s is not an upstream test" name)
    expected_failures

let suite =
  let tests = tests () in
  ( "check",
    Alcotest.test_case "expected_failures" `Quick (test_expected_failures tests)
    :: List.map test_case tests )
