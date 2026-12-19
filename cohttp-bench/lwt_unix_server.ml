module Server = Cohttp_lwt_unix.Server

let length = 2053
let text = String.make length 'a'
let headers = Cohttp.Header.of_list [ ("content-length", Int.to_string length) ]

let server_callback _conn _req _body =
  Server.respond_string ~headers ~status:`OK ~body:text ()

let main () =
  let open Lwt.Syntax in
  let* ctx = Conduit_lwt_unix.init ~src:"127.0.0.1" () in
  let ctx = Cohttp_lwt_unix.Net.init ~ctx () in
  Server.create ~backlog:11_000 ~ctx (Server.make ~callback:server_callback ())

let () =
  Printexc.record_backtrace true;
  Logs.set_level (Some Info);
  Logs.set_reporter (Logs_fmt.reporter ());
  ignore (Lwt_main.run (main ()))
