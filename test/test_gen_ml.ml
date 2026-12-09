(** Tests for {!Fpp.Gen_ml}: its targets and names. The state machines and
    topologies it generates are tested by {!Test_gen_ml_sm} and
    {!Test_gen_ml_topology}. *)

(* {1 Names} *)

(* Each target reads back from its name, in any case, and MacOS from its
   alias. *)
let test_targets () =
  let target = Alcotest.testable Fmt.nop ( = ) in
  List.iter
    (fun t ->
      let name = Fpp.Gen_ml.string_of_target t in
      Alcotest.(check (option target))
        name (Some t)
        (Fpp.Gen_ml.target_of_string (String.uppercase_ascii name)))
    Fpp.Gen_ml.targets;
  Alcotest.(check (list string))
    "names"
    [
      "unix"; "macosx"; "xen"; "qubes"; "hvt"; "spt"; "virtio"; "muen"; "genode";
    ]
    (List.map Fpp.Gen_ml.string_of_target Fpp.Gen_ml.targets);
  Alcotest.(check (option target))
    "macos" (Some Fpp.Gen_ml.MacOS)
    (Fpp.Gen_ml.target_of_string "macos");
  Alcotest.(check (option target))
    "unknown" None
    (Fpp.Gen_ml.target_of_string "solo5")

let test_module_name () =
  Alcotest.(check string)
    "capitalised" "SysTop"
    (Fpp.Gen_ml.module_name "sysTop")

(* {1 Suite} *)

let suite =
  ( "gen_ml",
    [
      Alcotest.test_case "targets" `Quick test_targets;
      Alcotest.test_case "module_name" `Quick test_module_name;
    ] )
