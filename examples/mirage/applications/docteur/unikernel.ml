open Lwt.Infix
open Cmdliner
module Log = (val Logs.src_log Logs.default : Logs.LOG)

let filename =
  let doc = Arg.info ~doc:"The filename to print out." [ "filename" ] in
  Arg.(required & opt (some string) None doc)

module Make (Store : Mirage_kv.RO) = struct
  module Key = Mirage_kv.Key

  let start ~filename store =
    Store.get store (Key.v filename) >|= function
    | Error err -> Log.err (fun m -> m "Error: %a." Store.pp_error err)
    | Ok str -> Log.info (fun m -> m "%s" str)
end
