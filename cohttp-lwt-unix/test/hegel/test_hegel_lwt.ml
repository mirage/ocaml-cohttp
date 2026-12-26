open Lwt.Syntax
open Cohttp_hegel
module Body = Cohttp_lwt.Body
module Server = Cohttp_lwt_unix.Server
module Handler = Server_suite.Handler

let stream pieces = Body.of_stream (Lwt_stream.of_list pieces)

let serve path =
  let callback _conn req body =
    let* body =
      if Handler.reads_body req then Body.to_string body else Lwt.return ""
    in
    let body =
      match Handler.reply req body with
      | `String s -> Body.of_string s
      | `Stream pieces -> stream pieces
    in
    Server.respond ~status:`OK ~body ()
  in
  Lwt_main.run
    (Server.create ~on_exn:ignore
       ~mode:(`Unix_domain_socket (`File path))
       (Server.make ~callback ()))

let run ~finished (call : Client_suite.call) =
  let rec until_finished () =
    if finished () then Lwt.return_unit
    else Lwt.bind (Lwt_unix.sleep 0.0005) until_finished
  in
  let body =
    if call.chunked then stream call.pieces else Body.of_string_list call.pieces
  in
  let call () =
    let* res, body =
      Cohttp_lwt_unix.Client.call ~headers:call.headers ~body
        ~chunked:call.chunked call.meth (Uri.of_string call.uri)
    in
    let+ body = Body.to_string body in
    (res, body)
  in
  Lwt_main.run (Lwt.finalize call until_finished)

let () =
  let server = Server_suite.tests ~fork:Lwt_unix.fork ~name:"lwt" serve in
  Alcotest.run "cohttp-lwt-unix properties"
    [ server; Client_suite.tests ~name:"lwt" run ]
