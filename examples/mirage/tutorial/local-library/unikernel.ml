let start () =
  Logs.info (fun f ->
      f "The hello library has a message for you: %s" Hello.message);
  Lwt.return_unit
