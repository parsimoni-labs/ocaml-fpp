(** Conformance with the upstream fpp-check tests vendored under
    [upstream/fpp-check] by [scripts/sync_upstream.ml].

    Each directory with a [tests.sh] holds the tests that file lists. Test [t]
    checks [t.fpp], and [t.ref.txt] is what fpp-check prints on it: nothing when
    it accepts the input, an error otherwise. ofpp agrees with an empty
    [t.ref.txt] when it reports no error, and with an error when one of its
    errors is at the line and column of the location fpp-check prints before
    [error:], or on any line [t.ref.txt] points at when it prints none there.
    Warnings do not count. A test that ofpp gets wrong must be in
    {!expected_failures}, and a test listed there must still disagree. *)

let root = Filename.concat Test_helpers.Upstream.dir "fpp-check"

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

(** The tests ofpp gets wrong, with the reason. *)

let expected_failures : (string * string) list =
  [
    ( "array/dictionary_not_displayable",
      "ofpp locates a definition or specifier at its name" );
    ( "array/format_alias_float_not_int",
      "ofpp locates a format string at the keyword format" );
    ( "array/format_alias_int_not_rational",
      "ofpp locates a format string at the keyword format" );
    ( "array/format_alias_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "array/format_bad_syntax",
      "ofpp locates a format string at the keyword format" );
    ( "array/format_float_not_int",
      "ofpp locates a format string at the keyword format" );
    ( "array/format_int_not_rational",
      "ofpp locates a format string at the keyword format" );
    ( "array/format_missing_repl",
      "ofpp locates a format string at the keyword format" );
    ( "array/format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "array/format_precision_too_large",
      "ofpp locates a format string at the keyword format" );
    ( "array/format_too_many_repls",
      "ofpp locates a format string at the keyword format" );
    ( "command/async_passive",
      "ofpp locates a definition or specifier at its name" );
    ("command/bad_opcode", "ofpp locates a string literal at its closing quote");
    ( "command/bad_priority",
      "ofpp locates a string literal at its closing quote" );
    ( "command/duplicate_name",
      "ofpp locates a definition or specifier at its name" );
    ( "command/duplicate_name_param_save",
      "ofpp locates a definition or specifier at its name" );
    ( "command/duplicate_name_param_set",
      "ofpp locates a definition or specifier at its name" );
    ( "command/duplicate_opcode_explicit",
      "ofpp locates a definition or specifier at its name" );
    ( "command/duplicate_opcode_implicit",
      "ofpp locates a definition or specifier at its name" );
    ( "command/missing_ports",
      "ofpp locates a definition or specifier at its name" );
    ( "command/not_displayable",
      "ofpp locates a parameter type error at the parameter" );
    ("command/ref_params", "ofpp locates a definition or specifier at its name");
    ( "component/active_no_async_input",
      "ofpp locates a definition or specifier at its name" );
    ( "component/array_alias_format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "component/array_default_error",
      "ofpp locates a string literal at its closing quote" );
    ( "component/array_format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "component/enum_default_error",
      "ofpp locates a string literal at its closing quote" );
    ( "component/queued_no_async_input",
      "ofpp locates a definition or specifier at its name" );
    ( "component/shadowed_constant_error",
      "ofpp locates a common type error at the element" );
    ( "component/shadowed_type_error",
      "ofpp locates a definition or specifier at its name" );
    ( "component/struct_alias_format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "component/struct_default_error",
      "ofpp locates a struct conversion error at the member" );
    ( "component/struct_format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "component_instance_def/active_no_queue_size",
      "ofpp locates a definition or specifier at its name" );
    ( "component_instance_def/passive_stack_size",
      "ofpp locates a binary expression at its left operand" );
    ( "component_instance_def/queued_no_queue_size",
      "ofpp locates a definition or specifier at its name" );
    ( "component_instance_def/queued_stack_size",
      "ofpp locates a binary expression at its left operand" );
    ( "component_instance_def/shadowed_error",
      "ofpp locates a definition or specifier at its name" );
    ( "connection_direct/invalid_port_instance",
      "ofpp reports the instance, not the missing port" );
    ( "connection_pattern/duplicate_pattern",
      "ofpp locates a definition or specifier at its name" );
    ( "constant/dictionary_error",
      "ofpp locates a definition or specifier at its name" );
    ( "constant/shadowed_error",
      "ofpp locates a common type error at the element" );
    ("constant/undef_3", "ofpp locates an undefined member at its qualifier");
    ( "container/duplicate_id_explicit",
      "ofpp locates a definition or specifier at its name" );
    ( "container/duplicate_id_implicit",
      "ofpp locates a definition or specifier at its name" );
    ( "container/duplicate_name",
      "ofpp locates a definition or specifier at its name" );
    ( "container/id_not_numeric",
      "ofpp locates a string literal at its closing quote" );
    ( "container/missing_ports",
      "ofpp locates a definition or specifier at its name" );
    ( "container/missing_product_recv_port",
      "ofpp locates a definition or specifier at its name" );
    ( "container/missing_product_send_port",
      "ofpp locates a definition or specifier at its name" );
    ( "container/priority_not_numeric",
      "ofpp locates a string literal at its closing quote" );
    ("cycle/alias", "ofpp locates a definition or specifier at its name");
    ("cycle/array", "ofpp locates a definition or specifier at its name");
    ("cycle/constant_1", "ofpp locates a definition or specifier at its name");
    ("cycle/constant_2", "ofpp locates a definition or specifier at its name");
    ("cycle/enum", "ofpp locates a definition or specifier at its name");
    ("cycle/enum_constant", "ofpp reports an undefined symbol, not the cycle");
    ( "cycle/sizeof_string_1",
      "ofpp locates a definition or specifier at its name" );
    ( "cycle/sizeof_string_2",
      "ofpp locates a definition or specifier at its name" );
    ("cycle/struct", "ofpp locates a definition or specifier at its name");
    ("enum/bad_constant", "ofpp locates a string literal at its closing quote");
    ( "enum/invalid_constants",
      "ofpp locates a definition or specifier at its name" );
    ( "enum/missing_constant",
      "ofpp locates a definition or specifier at its name" );
    ( "enum/undef_constant_2",
      "ofpp locates an undefined member at its qualifier" );
    ("event/bad_id", "ofpp locates a string literal at its closing quote");
    ("event/bad_throttle", "ofpp locates a string literal at its closing quote");
    ( "event/duplicate_id_explicit",
      "ofpp locates a definition or specifier at its name" );
    ( "event/duplicate_id_implicit",
      "ofpp locates a definition or specifier at its name" );
    ( "event/duplicate_name",
      "ofpp locates a definition or specifier at its name" );
    ( "event/format_alias_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "event/format_missing_repl",
      "ofpp locates a format string at the keyword format" );
    ( "event/format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "event/format_too_many_repls",
      "ofpp locates a format string at the keyword format" );
    ("event/missing_ports", "ofpp locates a definition or specifier at its name");
    ( "event/not_displayable",
      "ofpp locates a parameter type error at the parameter" );
    ("event/ref_params", "ofpp locates a definition or specifier at its name");
    ("expr/add_error", "ofpp locates a binary expression at its left operand");
    ("expr/array_error", "ofpp locates a common type error at the element");
    ("expr/div_by_zero", "ofpp locates a division by zero at the division");
    ("expr/dot_bad_expr", "ofpp locates a member selection at its stem");
    ( "expr/string_concat_error",
      "ofpp locates a binary expression at its left operand" );
    ( "framework_defs/dp_state_not_enum",
      "ofpp locates a definition or specifier at its name" );
    ( "framework_defs/fw_assert_arg_type_not_integer",
      "ofpp locates a definition or specifier at its name" );
    ( "framework_defs/fw_event_id_type_not_alias_type",
      "ofpp locates a definition or specifier at its name" );
    ( "framework_defs/fw_index_type_not_signed",
      "ofpp locates a definition or specifier at its name" );
    ( "framework_defs/fw_log_string_max_size_not_integer",
      "ofpp locates a definition or specifier at its name" );
    ( "framework_defs/fw_obj_simple_reg_buff_size_not_integer",
      "ofpp locates a definition or specifier at its name" );
    ( "framework_defs/fw_opcode_type_not_alias_type",
      "ofpp locates a definition or specifier at its name" );
    ( "framework_defs/fw_size_type_not_unsigned",
      "ofpp locates a definition or specifier at its name" );
    ( "framework_defs/proc_type_not_module_qualified",
      "ofpp locates a definition or specifier at its name" );
    ( "framework_defs/user_data_size_not_integer",
      "ofpp locates a definition or specifier at its name" );
    ( "framework_defs/user_data_size_not_module_qualified",
      "ofpp locates a definition or specifier at its name" );
    ( "instance_spec/duplicate_instance",
      "ofpp locates a definition or specifier at its name" );
    ( "interface/async_port_in_passive",
      "ofpp locates a definition or specifier at its name" );
    ( "interface/conflict_name",
      "ofpp locates a definition or specifier at its name" );
    ("interface/cycles", "ofpp locates a definition or specifier at its name");
    ( "interface/duplicate_import",
      "ofpp locates a definition or specifier at its name" );
    ( "interface/duplicate_name",
      "ofpp locates a definition or specifier at its name" );
    ( "internal_port/bad_priority",
      "ofpp locates a string literal at its closing quote" );
    ( "internal_port/duplicate",
      "ofpp locates a definition or specifier at its name" );
    ( "internal_port/duplicate_general",
      "ofpp locates a definition or specifier at its name" );
    ( "internal_port/passive",
      "ofpp locates a definition or specifier at its name" );
    ( "internal_port/ref_params",
      "ofpp locates a definition or specifier at its name" );
    ( "invalid_symbols/constant_integer_as_qualifier",
      "ofpp locates a member selection at its stem" );
    ( "numeric_shift/shift_invalid_type_error",
      "ofpp locates a string literal at its closing quote" );
    ("param/bad_id", "ofpp locates a string literal at its closing quote");
    ( "param/bad_save_opcode",
      "ofpp locates a string literal at its closing quote" );
    ( "param/bad_set_opcode",
      "ofpp locates a string literal at its closing quote" );
    ( "param/duplicate_id_explicit",
      "ofpp locates a definition or specifier at its name" );
    ( "param/duplicate_id_implicit",
      "ofpp locates a definition or specifier at its name" );
    ( "param/duplicate_name",
      "ofpp locates a definition or specifier at its name" );
    ( "param/duplicate_save_opcode_explicit",
      "ofpp locates a definition or specifier at its name" );
    ( "param/duplicate_save_opcode_implicit",
      "ofpp locates a definition or specifier at its name" );
    ( "param/duplicate_set_opcode_explicit",
      "ofpp locates a definition or specifier at its name" );
    ( "param/duplicate_set_opcode_implicit",
      "ofpp locates a definition or specifier at its name" );
    ("param/missing_ports", "ofpp locates a definition or specifier at its name");
    ("param/not_displayable", "ofpp locates a type error at the specifier name");
    ( "port_instance/async_input_passive",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/async_input_return_value",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/async_product_recv_passive",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/bad_array_size",
      "ofpp locates a string literal at its closing quote" );
    ( "port_instance/bad_priority",
      "ofpp locates a string literal at its closing quote" );
    ( "port_instance/bad_priority_product_recv",
      "ofpp locates a string literal at its closing quote" );
    ( "port_instance/duplicate_command_recv",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/duplicate_general",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/shadowed_time_get",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/special_input_kind_command",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/special_input_kind_missing_product_recv",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_command_recv",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_command_reg",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_command_resp",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_event",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_param_get",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_param_set",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_product_recv",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_product_request",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_product_send",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_telemetry",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_text_event",
      "ofpp locates a definition or specifier at its name" );
    ( "port_instance/undef_time_get",
      "ofpp locates a definition or specifier at its name" );
    ( "port_matching/mismatched_sizes",
      "ofpp locates a definition or specifier at its name" );
    ( "port_matching/repeated_name",
      "ofpp locates a definition or specifier at its name" );
    ( "port_matching/template_mismatched_port_numbers",
      "ofpp locates a port number mismatch at the connection" );
    ( "port_numbering/mismatched_port_numbers",
      "ofpp locates a port number mismatch at the connection" );
    ( "record/duplicate_id_explicit",
      "ofpp locates a definition or specifier at its name" );
    ( "record/duplicate_id_implicit",
      "ofpp locates a definition or specifier at its name" );
    ( "record/duplicate_name",
      "ofpp locates a definition or specifier at its name" );
    ( "record/id_not_numeric",
      "ofpp locates a string literal at its closing quote" );
    ( "record/missing_ports",
      "ofpp locates a definition or specifier at its name" );
    ( "record/missing_product_recv_port",
      "ofpp locates a definition or specifier at its name" );
    ( "record/missing_product_send_port",
      "ofpp locates a definition or specifier at its name" );
    ("record/not_displayable", "ofpp locates a type error at the specifier name");
    ("redef/array", "ofpp locates a definition or specifier at its name");
    ("redef/component", "ofpp locates a definition or specifier at its name");
    ( "redef/component_array",
      "ofpp locates a definition or specifier at its name" );
    ( "redef/component_enum",
      "ofpp locates a definition or specifier at its name" );
    ( "redef/component_instance",
      "ofpp locates a definition or specifier at its name" );
    ( "redef/component_instance_module",
      "ofpp locates a definition or specifier at its name" );
    ( "redef/component_state_machine",
      "ofpp locates a definition or specifier at its name" );
    ( "redef/component_struct",
      "ofpp locates a definition or specifier at its name" );
    ("redef/constant", "ofpp locates a definition or specifier at its name");
    ( "redef/constant_in_module",
      "ofpp locates a definition or specifier at its name" );
    ( "redef/constant_module",
      "ofpp locates a definition or specifier at its name" );
    ( "redef/constant_state_machine",
      "ofpp locates a definition or specifier at its name" );
    ("redef/enum", "ofpp locates a definition or specifier at its name");
    ("redef/enum_module", "ofpp locates a definition or specifier at its name");
    ( "redef/module_component",
      "ofpp locates a definition or specifier at its name" );
    ( "redef/module_component_instance",
      "ofpp locates a definition or specifier at its name" );
    ( "redef/module_constant",
      "ofpp locates a definition or specifier at its name" );
    ("redef/module_enum", "ofpp locates a definition or specifier at its name");
    ("redef/module_port", "ofpp locates a definition or specifier at its name");
    ( "redef/module_state_machine",
      "ofpp locates a definition or specifier at its name" );
    ( "redef/module_topology",
      "ofpp locates a definition or specifier at its name" );
    ("redef/module_type", "ofpp locates a definition or specifier at its name");
    ("redef/port", "ofpp locates a definition or specifier at its name");
    ("redef/port_module", "ofpp locates a definition or specifier at its name");
    ("redef/state_machine", "ofpp locates a definition or specifier at its name");
    ("redef/struct", "ofpp locates a definition or specifier at its name");
    ("redef/topology", "ofpp locates a definition or specifier at its name");
    ( "redef/topology_module",
      "ofpp locates a definition or specifier at its name" );
    ("redef/type", "ofpp locates a definition or specifier at its name");
    ("redef/type_module", "ofpp locates a definition or specifier at its name");
    ( "spec_init/duplicate_phase",
      "ofpp locates a definition or specifier at its name" );
    ( "spec_loc/abs_type_dictionary_error",
      "ofpp locates a definition or specifier at its name" );
    ( "spec_loc/abs_type_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/alias_type_dictionary_error",
      "ofpp locates a definition or specifier at its name" );
    ( "spec_loc/alias_type_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/array_dictionary_error",
      "ofpp locates a definition or specifier at its name" );
    ( "spec_loc/array_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/component_instance_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/component_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/constant_dictionary_error",
      "ofpp locates a definition or specifier at its name" );
    ( "spec_loc/constant_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/enum_dictionary_error",
      "ofpp locates a definition or specifier at its name" );
    ("spec_loc/enum_path_error", "ofpp locates a location path at the specifier");
    ( "spec_loc/interface_path_error",
      "ofpp locates a location path at the specifier" );
    ("spec_loc/port_path_error", "ofpp locates a location path at the specifier");
    ("spec_loc/shadowed_error", "ofpp locates a location path at the specifier");
    ( "spec_loc/state_machine_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/struct_dictionary_error",
      "ofpp locates a definition or specifier at its name" );
    ( "spec_loc/struct_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/system_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/template_body_expanded_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/template_body_inconsistent_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/template_body_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/template_path_error",
      "ofpp locates a location path at the specifier" );
    ( "spec_loc/topology_path_error",
      "ofpp locates a location path at the specifier" );
    ( "state_machine/constants/shadowed_error",
      "ofpp locates a common type error at the element" );
    ( "state_machine/initial_transitions/choice_cycle",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/no_substates",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/sm_choice_bad_parent_else",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/sm_choice_bad_parent_if",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/sm_mismatched_parents",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/sm_multiple_transitions",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/sm_no_transition",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/state_choice_bad_parent_else",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/state_choice_bad_parent_if",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/state_mismatched_parents",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/state_multiple_transitions",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/initial_transitions/state_no_transition",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/action",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/choice",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/constant",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/guard",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/nested_choice",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/nested_state",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/signal",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/state",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/state_choice",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/state_enum",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/redef/type",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/transition_graph/choice_cycle",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/transition_graph/shadowed_state_error",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/transition_graph/unreachable_choice",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/transition_graph/unreachable_state",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/typed_elements/choice_i32_f32",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/typed_elements/choice_shadowed_error",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/typed_elements/choice_u32_bool",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/typed_elements/choice_u32_bool_transitive",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/typed_elements/sm_choice_bad_else_action_type",
      "ofpp locates a typed action at its transition" );
    ( "state_machine/typed_elements/sm_choice_bad_guard_type",
      "ofpp locates a typed guard at its transition" );
    ( "state_machine/typed_elements/sm_choice_bad_if_action_type",
      "ofpp locates a typed action at its transition" );
    ( "state_machine/typed_elements/sm_initial_bad_action_type",
      "ofpp locates a typed action at its transition" );
    ( "state_machine/typed_elements/state_choice_bad_else_action_type",
      "ofpp locates a typed action at its transition" );
    ( "state_machine/typed_elements/state_choice_bad_guard_type",
      "ofpp locates a typed guard at its transition" );
    ( "state_machine/typed_elements/state_choice_bad_if_action_type",
      "ofpp locates a typed action at its transition" );
    ( "state_machine/typed_elements/state_choice_bad_if_action_type_f32_f64",
      "ofpp locates a typed action at its transition" );
    ( "state_machine/typed_elements/state_choice_bad_if_action_type_i16_i32",
      "ofpp locates a typed action at its transition" );
    ( "state_machine/typed_elements/state_external_transition_bad_action_type",
      "ofpp locates a typed action at its transition" );
    ( "state_machine/typed_elements/state_initial_bad_action_type",
      "ofpp locates a typed action at its transition" );
    ( "state_machine/typed_elements/state_self_transition_bad_action_type",
      "ofpp locates a typed action at its transition" );
    ( "state_machine/typed_elements/state_transition_bad_guard_type",
      "ofpp locates a typed guard at its transition" );
    ( "state_machine/types/array_alias_format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "state_machine/types/array_default_error",
      "ofpp locates a string literal at its closing quote" );
    ( "state_machine/types/array_format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "state_machine/types/enum_default_error",
      "ofpp locates a string literal at its closing quote" );
    ( "state_machine/types/shadowed_error",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine/types/struct_alias_format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "state_machine/types/struct_default_error",
      "ofpp locates a struct conversion error at the member" );
    ( "state_machine/types/struct_format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "state_machine_instance/bad_priority",
      "ofpp locates a string literal at its closing quote" );
    ( "state_machine_instance/inside_passive",
      "ofpp locates a definition or specifier at its name" );
    ( "state_machine_instance/outside_passive",
      "ofpp locates a definition or specifier at its name" );
    ( "struct/default_error",
      "ofpp locates a struct conversion error at the member" );
    ( "struct/dictionary_not_displayable",
      "ofpp locates a definition or specifier at its name" );
    ( "struct/format_alias_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "struct/format_bad_syntax",
      "ofpp locates a format string at the keyword format" );
    ( "struct/format_missing_repl",
      "ofpp locates a format string at the keyword format" );
    ( "struct/format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "struct/format_too_many_repls",
      "ofpp locates a format string at the keyword format" );
    ( "struct/size_not_numeric",
      "ofpp locates a string literal at its closing quote" );
    ("system/duplicate", "ofpp locates a definition or specifier at its name");
    ( "system/not_deployment_topology",
      "ofpp locates a definition or specifier at its name" );
    ( "template/duplicate_def",
      "ofpp locates a definition or specifier at its name" );
    ( "template/interfaces_invalid_port_instance",
      "ofpp locates an undefined member at its qualifier" );
    ( "template/interfaces_invalid_port_instance_name",
      "ofpp locates an undefined member at its qualifier" );
    ( "template/interfaces_invalid_port_instance_name_aliased",
      "ofpp locates an undefined member at its qualifier" );
    ( "template/interfaces_topology_arg_deployment",
      "ofpp locates a definition or specifier at its name" );
    ( "template/param_conflict_same_name_group",
      "ofpp locates a parameter conflict at the argument kind" );
    ( "template/struct_parameter_bad_concat",
      "ofpp locates a common type error at the element" );
    ("tlm_channel/bad_id", "ofpp locates a string literal at its closing quote");
    ( "tlm_channel/duplicate_id_explicit",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_channel/duplicate_id_implicit",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_channel/duplicate_name",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_channel/format_alias_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "tlm_channel/format_missing_repl",
      "ofpp locates a format string at the keyword format" );
    ( "tlm_channel/format_not_numeric",
      "ofpp locates a format string at the keyword format" );
    ( "tlm_channel/format_too_many_repls",
      "ofpp locates a format string at the keyword format" );
    ( "tlm_channel/limit_not_numeric",
      "ofpp locates a string literal at its closing quote" );
    ( "tlm_channel/missing_ports",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_channel/not_displayable",
      "ofpp locates a type error at the specifier name" );
    ( "tlm_packets/bad_channel",
      "ofpp locates an undefined member at its qualifier" );
    ( "tlm_packets/bad_omit_channel",
      "ofpp locates an undefined member at its qualifier" );
    ( "tlm_packets/channel_neither_used_nor_omitted",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_packets/channel_used_and_omitted",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_packets/duplicate_id_explicit",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_packets/duplicate_id_implicit",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_packets/duplicate_packet_name",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_packets/duplicate_set_name",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_packets/id_not_numeric",
      "ofpp locates a string literal at its closing quote" );
    ( "tlm_packets/level_not_numeric",
      "ofpp locates a string literal at its closing quote" );
    ( "tlm_packets/not_deployment_topology",
      "ofpp locates a definition or specifier at its name" );
    ( "tlm_packets/shadowed_instance_error",
      "ofpp locates an undefined member at its qualifier" );
    ( "top_import/deployment_topology",
      "ofpp locates a definition or specifier at its name" );
    ( "top_import/duplicate_topology",
      "ofpp locates a definition or specifier at its name" );
    ( "top_import/shadowed_error",
      "ofpp locates a definition or specifier at its name" );
    ("top_ports/out_to_out", "ofpp locates a direction error at the target port");
    ( "type/alias_dictionary_not_displayable",
      "ofpp locates a definition or specifier at its name" );
    ( "type/string_size_not_numeric",
      "ofpp locates a string literal at its closing quote" );
  ]

(* ── Running ofpp ─────────────────────────────────────────────────── *)

(* The errors of fpp-check, without the analyses of ofpp. *)
let config =
  Fpp.Check.config ~warning_spec:[ Fpp.Check.Disable_all ] ~error_spec:[]

type error = { file : string; line : int; col : int; text : string }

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
                col = d.loc.col;
                text = Fmt.str "%a" Fpp.Check.pp_diagnostic d;
              }
          else None)
      |> Result.ok
  | exception Fpp.Parse_error e -> Error e

(* ── Discovery ────────────────────────────────────────────────────── *)

type test = { name : string; files : string list; ref_txt : string }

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
              ref_txt = Test_helpers.Upstream.read (file (t ^ ".ref.txt"));
            })
          (Test_helpers.Upstream.tests (file "tests.sh")))
    (dirs "")

(* ── Verdict ──────────────────────────────────────────────────────── *)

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
      let positions = Test_helpers.Upstream.ref_positions t.ref_txt in
      let at e =
        Test_helpers.Upstream.at positions ~file:e.file ~line:e.line ~col:e.col
      in
      if positions = [] || List.exists at errs then None
      else
        Fmt.kstr Option.some
          "no error of ofpp is at the location of fpp-check's error:\n\
           %s\n\
           ofpp:\n\
           %s"
          t.ref_txt (texts errs)

(* fpp-check prints its error at the location before [error:], then notes. *)
let test_ref_positions () =
  let loc = "[ local path prefix ]/compiler/tools/fpp-check/test/d/t.fpp" in
  let check name expected ref_txt =
    Alcotest.(check (list (triple string int (option int))))
      name expected
      (List.map
         (fun (p : Test_helpers.Upstream.position) -> (p.file, p.line, p.col))
         (Test_helpers.Upstream.ref_positions ref_txt))
  in
  check "error with notes"
    [ ("t.fpp", 3, Some 5) ]
    (String.concat "\n"
       [
         "fpp-check";
         loc ^ ":3.5";
         "    constant c = 1";
         "    ^";
         "  expanded at " ^ loc ^ ":6.1";
         "error: redefinition of symbol c";
         "previous definition is here:";
         loc ^ ":8.1";
       ]);
  check "error without location"
    [ ("t.fpp", 2, None); ("t.fpp", 1, None) ]
    (String.concat "\n"
       [
         "fpp-check";
         "error: base ID 256 for instance a lies inside the ID range of b";
         "a is defined here";
         loc ^ ":2.1";
         "b is defined here";
         loc ^ ":1.1";
       ])

let suite =
  let verdicts =
    List.map (fun t -> (t.name, lazy (disagreement t))) (tests ())
  in
  ( "check",
    Alcotest.test_case "ref_positions" `Quick test_ref_positions
    :: Test_helpers.Upstream.cases ~expected_failures verdicts )
