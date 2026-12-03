open Lwt.Infix
module Log = (val Logs.src_log Logs.default : Logs.LOG)

let start () =
  let heads =
    Mirage_sleep.ns (Duration.of_sec 1) >|= fun () ->
    Log.info (fun m -> m "Heads")
  in
  let tails =
    Mirage_sleep.ns (Duration.of_sec 2) >|= fun () ->
    Log.info (fun m -> m "Tails")
  in
  heads <&> tails >|= fun () -> Log.info (fun m -> m "Finished")
