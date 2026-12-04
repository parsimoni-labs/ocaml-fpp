open Lwt.Infix
module Log = (val Logs.src_log Logs.default : Logs.LOG)

module Main (S : Tcpip.Stack.V4V6) = struct
  let start ~port s =
    S.TCP.listen (S.tcp s) ~port (fun flow ->
        let dst, dst_port = S.TCP.dst flow in
        Log.info (fun f ->
            f "new tcp connection from IP %s on port %d" (Ipaddr.to_string dst)
              dst_port);
        S.TCP.read flow >>= function
        | Ok `Eof ->
            Log.info (fun f -> f "Closing connection!");
            Lwt.return_unit
        | Error e ->
            Log.warn (fun f ->
                f "Error reading data from established connection: %a"
                  S.TCP.pp_error e);
            Lwt.return_unit
        | Ok (`Data b) ->
            Log.debug (fun f ->
                f "read: %d bytes:\n%s" (Cstruct.length b) (Cstruct.to_string b));
            S.TCP.close flow);

    S.listen s
end
