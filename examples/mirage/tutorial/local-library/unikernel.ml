module Log = (val Logs.src_log Logs.default : Logs.LOG)

let start () =
  Log.info (fun f ->
      f "The hello library has a message for you: %s" Hello.message);
  Lwt.return_unit
