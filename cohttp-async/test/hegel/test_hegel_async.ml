open Async
open Cohttp_hegel
module Body = Cohttp_async.Body
module Server = Cohttp_async.Server
module Handler = Server_suite.Handler

let serve path =
  let callback ~body _addr req =
    (if Handler.reads_body req then Body.to_string body else return "")
    >>= fun body ->
    match Handler.reply req body with
    | `String s -> Server.respond_string s
    | `Stream pieces -> Server.respond_with_pipe (Pipe.of_list pieces)
  in
  don't_wait_for
    (Server.create ~on_handler_error:`Ignore
       (Tcp.Where_to_listen.of_file path)
       callback
    >>| ignore);
  Core.never_returns (Scheduler.go ())

let run ~finished (call : Client_suite.call) =
  let rec until_finished () =
    if finished () then return ()
    else Clock_ns.after (Core.Time_ns.Span.of_int_us 500) >>= until_finished
  in
  let body =
    if call.chunked then Body.of_pipe (Pipe.of_list call.pieces)
    else `Strings call.pieces
  in
  let call () =
    Cohttp_async.Client.call ~headers:call.headers ~body ~chunked:call.chunked
      call.meth (Uri.of_string call.uri)
    >>= fun (res, body) ->
    Body.to_string body >>| fun body -> (res, body)
  in
  Thread_safe.block_on_async_exn (fun () ->
      Monitor.protect call ~finally:until_finished)

let () =
  let server = Server_suite.tests ~name:"async" serve in
  Alcotest.run "cohttp-async properties"
    [ server; Client_suite.tests ~name:"async" run ]
