open Lwt.Infix
module Log = (val Logs.src_log Logs.default : Logs.LOG)

let start () =
  Lwt.join
    [
      ( Mirage_sleep.ns (Duration.of_sec 1) >|= fun () ->
        Log.info (fun m -> m "Heads") );
      ( Mirage_sleep.ns (Duration.of_sec 2) >|= fun () ->
        Log.info (fun m -> m "Tails") );
    ]
  >|= fun () -> Log.info (fun m -> m "Finished")
