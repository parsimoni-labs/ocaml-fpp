(* Vendors the fpp-check and fpp-syntax tests of a nasa/fpp revision into
   test/upstream, deleting what upstream removed. Run from the root of this
   repository:

     dune exec -- scripts/sync_upstream.exe [--from CLONE] REV

   REV is a tag or a commit. The script fetches it from GitHub, or reads it
   from the local clone CLONE, and writes the tag and its commit to
   test/upstream/VERSION. *)

let url = "https://github.com/nasa/fpp"
let version = "test/upstream/VERSION"

(* The test inputs, their expected outputs, and the shell files that say which
   tests a directory has and how upstream runs them. *)
let inputs = [ ".fpp"; ".fppi"; ".ref.txt" ]

type suite = {
  src : string;
  dst : string;
  scripts : string list;
  outside : (string * string) list;
      (** Inputs from outside [src] that the tests take, and where they are
          vendored. *)
}

let suites =
  [
    {
      src = "compiler/tools/fpp-check/test/";
      dst = "test/upstream/fpp-check";
      scripts = [ "/tests.sh"; "/run.sh" ];
      outside =
        [
          ( "compiler/tools/fpp-syntax/test/state-machine.fpp",
            "state_machine/ok.fpp" );
        ];
    };
    {
      src = "compiler/tools/fpp-syntax/test/";
      dst = "test/upstream/fpp-syntax";
      scripts = [ "/run" ];
      outside = [];
    };
  ]

let wanted suite path =
  List.exists
    (fun suffix -> String.ends_with ~suffix path)
    (inputs @ suite.scripts)

let git dir args =
  let ic =
    Unix.open_process_args_in "git"
      (Array.of_list ("git" :: "-C" :: dir :: args))
  in
  let lines = In_channel.input_lines ic in
  match Unix.close_process_in ic with
  | WEXITED 0 -> lines
  | _ -> Fmt.failwith "git %s failed" (String.concat " " args)

(* The blobs at [paths] of [commit], read through one git cat-file. *)
let blobs dir commit paths =
  let ic, oc =
    Unix.open_process_args "git" [| "git"; "-C"; dir; "cat-file"; "--batch" |]
  in
  let read path =
    output_string oc (commit ^ ":" ^ path ^ "\n");
    flush oc;
    let header = input_line ic in
    match String.split_on_char ' ' header with
    | [ _; "blob"; size ] ->
        let data = really_input_string ic (int_of_string size) in
        ignore (input_char ic);
        data
    | _ -> Fmt.failwith "%s: %s" path header
  in
  let data = List.map read paths in
  ignore (Unix.close_process (ic, oc));
  data

let read path = In_channel.with_open_bin path In_channel.input_all

let rec list_files dir rel =
  let path = Filename.concat dir rel in
  if Sys.is_directory path then
    Sys.readdir path |> Array.to_list |> List.sort String.compare
    |> List.concat_map (fun name ->
        list_files dir (if rel = "" then name else rel ^ "/" ^ name))
  else [ rel ]

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then (
    mkdir_p (Filename.dirname dir);
    Sys.mkdir dir 0o755)

let rec remove path =
  if Sys.is_directory path then (
    Array.iter
      (fun name -> remove (Filename.concat path name))
      (Sys.readdir path);
    Sys.rmdir path)
  else Sys.remove path

(* Removes [dir] and its parents up to [root] while they are empty. *)
let rec prune root dir =
  if dir <> root && Sys.readdir dir = [||] then (
    Sys.rmdir dir;
    prune root (Filename.dirname dir))

(* The files of [suite] at [commit], by path relative to [suite.dst]. *)
let upstream dir commit suite =
  let paths =
    git dir [ "ls-tree"; "-r"; "--name-only"; commit; "--"; suite.src ]
    |> List.filter (wanted suite)
  in
  let local path =
    String.sub path (String.length suite.src)
      (String.length path - String.length suite.src)
  in
  List.combine
    (List.map local paths @ List.map snd suite.outside)
    (blobs dir commit (paths @ List.map fst suite.outside))

type change = Added | Removed | Changed

(* Makes [suite.dst] hold [files] and returns what changed. *)
let update suite files =
  let old =
    if Sys.file_exists suite.dst then
      List.map (fun rel -> (rel, read (Filename.concat suite.dst rel)))
      @@ list_files suite.dst ""
    else []
  in
  let changes =
    List.filter_map
      (fun (rel, data) ->
        match List.assoc_opt rel old with
        | None -> Some (rel, Added)
        | Some d when d <> data -> Some (rel, Changed)
        | Some _ -> None)
      files
    @ List.filter_map
        (fun (rel, _) ->
          if List.mem_assoc rel files then None else Some (rel, Removed))
        old
  in
  List.iter
    (fun (rel, change) ->
      let path = Filename.concat suite.dst rel in
      match change with
      | Removed ->
          Sys.remove path;
          prune suite.dst (Filename.dirname path)
      | Added | Changed ->
          mkdir_p (Filename.dirname path);
          Out_channel.with_open_bin path (fun oc ->
              output_string oc (List.assoc rel files)))
    changes;
  changes

(* Prints the number of files added, removed and changed per directory. *)
let report suite changes =
  let dirs =
    List.sort_uniq String.compare
      (List.map (fun (rel, _) -> Filename.dirname rel) changes)
  in
  List.iter
    (fun dir ->
      let count c =
        List.length
          (List.filter
             (fun (rel, c') -> c = c' && Filename.dirname rel = dir)
             changes)
      in
      Fmt.pr "  %s: %d added, %d removed, %d changed@."
        (if dir = "." then suite.dst else suite.dst ^ "/" ^ dir)
        (count Added) (count Removed) (count Changed))
    dirs

(* Syncs the suites from [head] of the repository [dir], which is [rev]. *)
let sync dir head rev =
  let commit =
    match git dir [ "rev-parse"; head ^ "^{commit}" ] with
    | [ c ] -> c
    | _ -> Fmt.failwith "%s: not a commit" rev
  in
  let changes =
    List.concat_map
      (fun suite ->
        let changes = update suite (upstream dir commit suite) in
        report suite changes;
        changes)
      suites
  in
  let v = Fmt.str "%s\n%s\n" rev commit in
  let v_changed = (not (Sys.file_exists version)) || read version <> v in
  if v_changed then
    Out_channel.with_open_bin version (fun oc -> output_string oc v);
  if changes = [] && not v_changed then
    Fmt.pr "test/upstream already holds nasa/fpp %s (%s)@." rev commit
  else
    Fmt.pr
      "test/upstream now holds nasa/fpp %s (%s).@.Next: run dune test. The \
       expected_failures test lists every upstream test that ofpp now gets \
       wrong, as entries to paste into the expected_failures of \
       test/test_check.ml or test/test_fpp.ml with a reason, or to fix.@."
      rev commit

(* Fetches [rev] alone from GitHub into a temporary repository. *)
let with_fetch rev f =
  let dir = Filename.temp_dir "nasa-fpp" "" in
  Fun.protect
    ~finally:(fun () -> remove dir)
    (fun () ->
      ignore (git dir [ "init"; "-q" ]);
      ignore (git dir [ "fetch"; "-q"; "--depth"; "1"; url; rev ]);
      f dir "FETCH_HEAD")

let absolute dir =
  if Filename.is_relative dir then Filename.concat (Sys.getcwd ()) dir else dir

(* [dune exec] names the repository in DUNE_SOURCEROOT, so the script works
   from any directory, including with [--root]. *)
let () =
  let args =
    match Array.to_list Sys.argv with
    | [ p; "--from"; dir; rev ] -> [ p; "--from"; absolute dir; rev ]
    | [ p; rev; "--from"; dir ] -> [ p; "--from"; absolute dir; rev ]
    | args -> args
  in
  Option.iter Sys.chdir (Sys.getenv_opt "DUNE_SOURCEROOT");
  if not (Sys.file_exists "test/upstream") then (
    prerr_endline
      "sync_upstream: run it with dune exec from the ocaml-fpp repository";
    exit 2);
  match args with
  | [ _; rev ] -> (
      try with_fetch rev (fun dir head -> sync dir head rev)
      with Failure msg ->
        prerr_endline ("sync_upstream: " ^ msg);
        exit 1)
  | [ _; "--from"; dir; rev ] -> sync dir rev rev
  | _ ->
      prerr_endline "usage: sync_upstream [--from CLONE] REV";
      exit 2
