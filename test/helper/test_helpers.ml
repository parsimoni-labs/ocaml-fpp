(** Shared test utilities. *)

let parse s =
  match Fpp.parse_string s with
  | tu -> tu
  | exception Fpp.Parse_error e ->
      Alcotest.failf "parse error: %a" Fpp.pp_error e

let strip_trailing_ws s =
  String.split_on_char '\n' s
  |> List.map (fun line ->
      let len = String.length line in
      let i = ref (len - 1) in
      while !i >= 0 && (line.[!i] = ' ' || line.[!i] = '\t') do
        decr i
      done;
      String.sub line 0 (!i + 1))
  |> String.concat "\n"

let check_output ~msg actual expected =
  Alcotest.(check string)
    msg
    (strip_trailing_ws (String.trim expected))
    (strip_trailing_ws (String.trim actual))

let diags s = Fpp.Check.run Fpp.Check.default (parse s)

let diags_with_config ~warning_spec ~error_spec s =
  let config = Fpp.Check.config ~warning_spec ~error_spec in
  Fpp.Check.run config (parse s)

let errors s =
  diags s |> List.filter (fun (d : Fpp.Check.diagnostic) -> d.severity = `Error)

let warnings s =
  diags s
  |> List.filter (fun (d : Fpp.Check.diagnostic) -> d.severity = `Warning)

let msg_contains ~substr msg =
  let len = String.length substr in
  let mlen = String.length msg in
  if len > mlen then false
  else
    let found = ref false in
    for i = 0 to mlen - len do
      if String.sub msg i len = substr then found := true
    done;
    !found

let format_diags ds =
  String.concat "; " (List.map (fun (d : Fpp.Check.diagnostic) -> d.msg) ds)

let expect_error ~substr s =
  let errs = errors s in
  if
    not
      (List.exists
         (fun (d : Fpp.Check.diagnostic) -> msg_contains ~substr d.msg)
         errs)
  then
    Alcotest.failf "expected error containing %S, got: [%s]" substr
      (format_diags errs)

let expect_no_errors s =
  let errs = errors s in
  if errs <> [] then
    Alcotest.failf "expected no errors, got: [%s]" (format_diags errs)

let expect_warning ~substr s =
  let ws = warnings s in
  if
    not
      (List.exists
         (fun (d : Fpp.Check.diagnostic) -> msg_contains ~substr d.msg)
         ws)
  then
    Alcotest.failf "expected warning containing %S, got: [%s]" substr
      (format_diags ws)

let expect_no_warnings s =
  let ws = warnings s in
  if ws <> [] then
    Alcotest.failf "expected no warnings, got: [%s]" (format_diags ws)

module Upstream = struct
  let dir =
    let exe_dir = Filename.dirname Sys.executable_name in
    let candidates =
      [ Filename.concat exe_dir "upstream"; "test/upstream"; "upstream" ]
    in
    List.find_opt (fun d -> Sys.file_exists d && Sys.is_directory d) candidates
    |> Option.value ~default:"upstream"

  let read path = In_channel.with_open_bin path In_channel.input_all

  let tests script =
    let lines = String.split_on_char '\n' (read script) in
    let rec until = function
      | [] -> Fmt.failwith "%s: unterminated tests=\"...\"" script
      | l :: _ when String.trim l = "\"" -> []
      | l :: rest when String.trim l = "" -> until rest
      | l :: rest -> String.trim l :: until rest
    in
    let rec from = function
      | [] -> Fmt.failwith "%s: no tests=\"...\"" script
      | l :: rest when String.trim l = "tests=\"" -> until rest
      | _ :: rest -> from rest
    in
    from lines

  type position = { file : string; line : int; col : int option }

  (* The position of [word] if it is [path.fpp:line.col]. *)
  let position word =
    match String.rindex_opt word ':' with
    | None -> None
    | Some i -> (
        let path = String.sub word 0 i in
        let pos = String.sub word (i + 1) (String.length word - i - 1) in
        match String.split_on_char '.' pos with
        | [ line; col ]
          when Filename.check_suffix path ".fpp"
               || Filename.check_suffix path ".fppi" -> (
            match (int_of_string_opt line, int_of_string_opt col) with
            | Some line, Some col ->
                Some { file = Filename.basename path; line; col = Some col }
            | _ -> None)
        | _ -> None)

  let positions lines =
    List.concat_map (String.split_on_char ' ') lines |> List.filter_map position

  (* The tool prints the location of the error, then any template expansions or
     includes that lead to it, before the line [error: ...]; the notes after it
     point at other lines. An error with no location, such as a conflict between
     two instances, has only notes, and all their lines count. *)
  let ref_positions ref_txt =
    let lines = String.split_on_char '\n' ref_txt in
    let rec before_error acc = function
      | [] -> List.rev acc
      | l :: _ when String.starts_with ~prefix:"error:" l -> List.rev acc
      | l :: rest -> before_error (l :: acc) rest
    in
    match positions (before_error [] lines) with
    | main :: _ -> [ main ]
    | [] -> List.map (fun p -> { p with col = None }) (positions lines)

  let at positions ~file ~line ~col =
    List.exists
      (fun p ->
        p.file = Filename.basename file
        && p.line = line
        && Option.fold ~none:true ~some:(Int.equal col) p.col)
      positions

  (* The first line of [why], as the reason of an entry to paste. *)
  let entry (name, why) =
    let reason = List.hd (String.split_on_char '\n' why) in
    Fmt.str "    (%S, %S);" name reason

  let cases ~expected_failures verdicts =
    let check_list () =
      List.iter
        (fun (name, _) ->
          if not (List.mem_assoc name verdicts) then
            Alcotest.failf "expected_failures: %s is not an upstream test" name)
        expected_failures;
      let unlisted =
        List.filter_map
          (fun (name, why) ->
            match Lazy.force why with
            | Some why when not (List.mem_assoc name expected_failures) ->
                Some (name, why)
            | _ -> None)
          verdicts
      in
      if unlisted <> [] then
        Alcotest.failf
          "ofpp disagrees with upstream on tests that expected_failures does \
           not list; fix them, or list them with a reason:\n\
           %s"
          (String.concat "\n" (List.map entry unlisted))
    in
    let case (name, why) =
      Alcotest.test_case name `Quick (fun () ->
          match (Lazy.force why, List.assoc_opt name expected_failures) with
          | None, None | Some _, Some _ -> ()
          | Some why, None -> Alcotest.failf "%s: %s" name why
          | None, Some reason ->
              Alcotest.failf
                "%s agrees with upstream: remove it from expected_failures (%s)"
                name reason)
    in
    Alcotest.test_case "expected_failures" `Quick check_list
    :: List.map case verdicts
end
