module Log = (val Logs.src_log Logs.default : Logs.LOG)

module Main (KV : Mirage_kv.RO) = struct
  let start kv =
    let open Lwt.Infix in
    KV.list kv Mirage_kv.Key.empty >|= function
    | Error e -> Log.warn (fun f -> f "list error: %a" KV.pp_error e)
    | Ok entries ->
        Log.info (fun f ->
            f "tar archive contains %d entries" (List.length entries))
end
