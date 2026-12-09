(** Shared test utilities. *)

let parse ?filename s =
  match Fpp.parse_string ?filename s with
  | tu -> tu
  | exception Fpp.Parse_error e ->
      Alcotest.failf "parse error: %a in:\n%s" Fpp.pp_error e s

let parse_file ?includes file =
  match Fpp.parse_file ?includes file with
  | tu -> tu
  | exception Fpp.Parse_error e ->
      Alcotest.failf "parse error: %a" Fpp.pp_error e

let render pp items s =
  let tu = parse s in
  Fmt.str "%a" (fun ppf -> List.iter (pp tu ppf)) (items tu)

let with_files files f =
  let dir = Filename.temp_dir "fpp" "" in
  let path name = Filename.concat dir name in
  let write (name, content) =
    Out_channel.with_open_bin (path name) (fun oc -> output_string oc content)
  in
  Fun.protect
    ~finally:(fun () ->
      List.iter (fun (name, _) -> Sys.remove (path name)) files;
      Sys.rmdir dir)
    (fun () ->
      List.iter write files;
      f path)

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

(* [def name] in the modules of the qualified name [path] of [name]. *)
let in_modules def path =
  match List.rev path with
  | [] -> invalid_arg "Test_helpers.in_modules: empty name"
  | name :: modules ->
      List.fold_left
        (fun body m -> Fmt.str "module %s { %s }" m body)
        (def name) modules

let framework =
  let ports =
    Fpp.Ast.
      [
        Command_recv;
        Command_reg;
        Command_resp;
        Event;
        Param_get;
        Param_set;
        Product_get;
        Product_recv;
        Product_request;
        Product_send;
        Telemetry;
        Text_event;
        Time_get;
      ]
    |> List.map Fpp.Check.special_port_type
    |> List.sort_uniq compare
  in
  String.concat "; "
    (List.map (in_modules (Fmt.str "port %s")) ports
    @ [
        in_modules (Fmt.str "type %s = U16") Fpp.Check.string_length_type;
        in_modules (Fmt.str "constant %s = 80") Fpp.Check.string_size_default;
      ])

let diags s = Fpp.Check.run Fpp.Check.default (parse s)

let diags_with_config ~warning_spec ~error_spec s =
  let config = Fpp.Check.config ~warning_spec ~error_spec in
  Fpp.Check.run config (parse s)

let with_severity severity ds =
  List.filter (fun (d : Fpp.Check.diagnostic) -> d.severity = severity) ds

let errors s = with_severity `Error (diags s)

let line (d : Fpp.Check.diagnostic) =
  Fmt.str "%d:%d: %s" d.loc.line d.loc.col d.msg

let error_lines s =
  let position (d : Fpp.Check.diagnostic) = (d.loc.line, d.loc.col, d.msg) in
  List.map line
    (List.sort (fun a b -> compare (position a) (position b)) (errors s))

let warnings s = with_severity `Warning (diags s)

let msg_contains ~substr msg =
  let n = String.length substr in
  let rec go i =
    i + n <= String.length msg && (String.sub msg i n = substr || go (i + 1))
  in
  go 0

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

let walk root =
  let rec entries rel =
    Sys.readdir (Filename.concat root rel)
    |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun name ->
        let rel = Filename.concat rel name in
        if Sys.is_directory (Filename.concat root rel) then rel :: entries rel
        else [ rel ])
  in
  entries ""

module Upstream = struct
  let dir =
    let exe_dir = Filename.dirname Sys.executable_name in
    let candidates =
      [ Filename.concat exe_dir "upstream"; "test/upstream"; "upstream" ]
    in
    List.find_opt (fun d -> Sys.file_exists d && Sys.is_directory d) candidates
    |> Option.value ~default:"upstream"

  let read path = In_channel.with_open_bin path In_channel.input_all

  let fpp_files sub =
    let root = Filename.concat dir sub in
    if not (Sys.file_exists root && Sys.is_directory root) then []
    else
      walk root
      |> List.filter (fun rel ->
          Filename.check_suffix rel ".fpp"
          && not (Sys.is_directory (Filename.concat root rel)))
      |> List.map (Filename.concat sub)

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

  let at positions (loc : Fpp.Ast.loc) =
    List.exists
      (fun p ->
        p.file = Filename.basename loc.file
        && p.line = loc.line
        && Option.fold ~none:true ~some:(Int.equal loc.col) p.col)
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
