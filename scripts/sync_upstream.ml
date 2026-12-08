(* Vendors the fpp-check tests of a nasa/fpp checkout into
   test/upstream/fpp-check, replacing what is there. Run from the root of this
   repository:

     dune exec -- scripts/sync_upstream.exe ~/git/fpp [REV]

   REV defaults to origin/main. The tests come from the commit, not from the
   working tree of the checkout, and the commit is written to
   test/upstream/fpp-check/COMMIT. *)

let src = "compiler/tools/fpp-check/test/"
let dst = "test/upstream/fpp-check"

(* The test inputs, their expected outputs, and the shell files that say which
   tests a directory has (tests.sh) and how upstream runs them (run.sh). *)
let wanted path =
  List.exists
    (fun suffix -> String.ends_with ~suffix path)
    [ ".fpp"; ".fppi"; ".ref.txt"; "/tests.sh"; "/run.sh" ]

(* Inputs that a run.sh takes from outside the fpp-check tests, and where they
   are vendored. *)
let outside =
  [
    ("compiler/tools/fpp-syntax/test/state-machine.fpp", "state_machine/ok.fpp");
  ]

let git fpp args =
  let ic =
    Unix.open_process_args_in "git"
      (Array.of_list ("git" :: "-C" :: fpp :: args))
  in
  let lines = In_channel.input_lines ic in
  match Unix.close_process_in ic with
  | WEXITED 0 -> lines
  | _ -> Fmt.failwith "git %s failed" (String.concat " " args)

(* The blobs at [paths] of [commit], read through one git cat-file. *)
let blobs fpp commit paths =
  let ic, oc =
    Unix.open_process_args "git" [| "git"; "-C"; fpp; "cat-file"; "--batch" |]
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
  let data = List.map (fun path -> (path, read path)) paths in
  ignore (Unix.close_process (ic, oc));
  data

let rec remove path =
  if Sys.is_directory path then (
    Array.iter
      (fun name -> remove (Filename.concat path name))
      (Sys.readdir path);
    Sys.rmdir path)
  else Sys.remove path

let rec mkdir_p dir =
  if not (Sys.file_exists dir) then (
    mkdir_p (Filename.dirname dir);
    Sys.mkdir dir 0o755)

let write rel data =
  let path = Filename.concat dst rel in
  mkdir_p (Filename.dirname path);
  Out_channel.with_open_bin path (fun oc -> output_string oc data)

let sync fpp rev =
  if not (Sys.file_exists "test/upstream") then
    failwith "run from the root of the ocaml-fpp repository";
  let commit =
    match git fpp [ "rev-parse"; rev ^ "^{commit}" ] with
    | [ c ] -> c
    | _ -> Fmt.failwith "%s: not a commit" rev
  in
  let tests =
    git fpp [ "ls-tree"; "-r"; "--name-only"; commit; "--"; src ]
    |> List.filter wanted
  in
  if Sys.file_exists dst then remove dst;
  List.iter
    (fun (path, data) ->
      write
        (String.sub path (String.length src)
           (String.length path - String.length src))
        data)
    (blobs fpp commit tests);
  List.iter2
    (fun (_, rel) (_, data) -> write rel data)
    outside
    (blobs fpp commit (List.map fst outside));
  write "COMMIT" (commit ^ "\n");
  Fmt.pr "%d files from nasa/fpp %s@."
    (List.length tests + List.length outside)
    commit

let () =
  match Array.to_list Sys.argv with
  | [ _; fpp ] -> sync fpp "origin/main"
  | [ _; fpp; rev ] -> sync fpp rev
  | _ ->
      prerr_endline "usage: sync_upstream FPP_CHECKOUT [REV]";
      exit 2
