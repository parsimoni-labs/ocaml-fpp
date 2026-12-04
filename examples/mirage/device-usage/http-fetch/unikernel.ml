open Lwt.Infix
module Log = (val Logs.src_log Logs.default : Logs.LOG)

module Client (Client : Cohttp_lwt.S.Client) = struct
  let http_fetch ctx uri =
    Fmt.pr "Fetching %a with Cohttp\n" Uri.pp uri;
    Client.get ~ctx uri >>= fun (response, body) ->
    Cohttp_lwt.Body.to_string body >|= fun body ->
    Log.app (fun m ->
        m "%a" Sexplib0.Sexp.pp_hum (Cohttp.Response.sexp_of_t response));
    Log.app (fun m -> m "Received body length: %d\n" (String.length body));
    Log.app (fun m -> m "Cohttp fetch done\n------------\n")

  let start ~uri ctx =
    let uri = Uri.of_string uri in
    http_fetch ctx uri
end
