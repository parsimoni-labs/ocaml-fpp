open Cmdliner
open Lwt.Infix

let remote =
  let endp_c = Arg.conv Smart_git.Endpoint.(of_string, pp) in
  let doc = Arg.info ~doc:"Remote Git repository." [ "r"; "remote" ] in
  Arg.(required & opt (some endp_c) None doc)

module Make (Store : Git.S) (_ : sig end) = struct
  module Sync = Git.Mem.Sync (Store)

  let author () =
    {
      Git.User.name = "Romain Calascibetta";
      email = "romain.calascibetta@gmail.com";
      date =
        (let ptime = Mirage_ptime.now () in
         let tz =
           match Mirage_ptime.current_tz_offset_s () with
           | Some s ->
               let sign = if s < 0 then `Minus else `Plus in
               let hours = s / 3600 in
               let minutes = s mod 3600 / 60 in
               Some { Git.User.sign; hours; minutes }
           | None -> None
         in
         (Int64.of_float (Ptime.to_float_s ptime), tz));
    }

  let empty_tree = Store.Value.(tree (Tree.v []))
  let ( >>? ) = Lwt_result.bind

  let commit ?parent ~tree:root ~author msg =
    let open Store.Value in
    let parents = Option.fold ~none:[] ~some:(fun x -> [ x ]) parent in
    commit (Commit.make ~parents ~tree:root ~author ~committer:author msg)

  let failwith pp = function
    | Ok v -> Lwt.return v
    | Error err -> Fmt.kstr (fun s -> Lwt.fail (Failure s)) "%a" pp err

  let empty_commit branch git = function
    | None ->
        Store.write git empty_tree >>? fun (tree, _) ->
        Store.write git (commit ~tree ~author:(author ()) None)
        >>? fun (hash, _) -> Store.Ref.write git branch (Git.Reference.uid hash)
    | Some (_, _) -> (
        Store.Ref.resolve git branch >>= failwith Store.pp_error >>= fun hash ->
        Store.read_exn git hash >>= function
        | Git.Value.Commit parent ->
            let tree = Store.Value.Commit.tree parent in
            Store.write git (commit ~parent:hash ~tree ~author:(author ()) None)
            >>? fun (hash, _) ->
            Store.Ref.write git branch (Git.Reference.uid hash)
        | _ -> Fmt.failwith "%a is not a commit" Git.Reference.pp branch)

  let capabilities =
    [
      `Side_band_64k;
      `Multi_ack_detailed;
      `Ofs_delta;
      `Thin_pack;
      `Report_status;
    ]

  let start ~branch ~remote git ctx =
    let branch = Git.Reference.v branch in
    Sync.fetch ~capabilities ~ctx remote git ~deepen:(`Depth 1) `All
    >>= failwith Sync.pp_error >>= empty_commit branch git
    >>= failwith Store.pp_error
    >>= fun () ->
    Sync.push ~capabilities ~ctx remote git [ `Update (branch, branch) ]
    >>= failwith Sync.pp_error
    >>= fun () ->
    Sync.fetch ~capabilities ~ctx remote git ~deepen:(`Depth 1) `All
    >>= function
    | Ok (Some _) -> Lwt.return_unit
    | Ok None -> Lwt.return_unit
    | Error err -> Fmt.failwith "%a" Sync.pp_error err
end
