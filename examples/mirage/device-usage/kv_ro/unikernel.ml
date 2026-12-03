open Lwt.Infix
module Log = (val Logs.src_log Logs.default : Logs.LOG)

module Main (KV : Mirage_kv.RO) = struct
  let start kv =
    let our_secret = "foo\n" in
    KV.get kv (Mirage_kv.Key.v "secret") >|= function
    | Error e ->
        Log.warn (fun f ->
            f "Could not compare the secret against a known constant: %a"
              KV.pp_error e)
    | Ok stored_secret -> (
        match String.compare our_secret stored_secret with
        | 0 ->
            Log.info (fun f ->
                f "Contents of extremely secret vital storage confirmed!")
        | _ -> Log.warn (fun f -> f "The secret provided does not match!"))
end
