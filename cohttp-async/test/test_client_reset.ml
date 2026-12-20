(* A server that closes the connection while the client sends a large request
   body: the call fails, and nothing else reaches the monitor of the call,
   which would end the program. *)

(* [Unix] of the unix library, which [Async] hides. *)
module Std_unix = Unix
open Base
open Async

(* A server, in a system thread, that reads the start of a request, then closes
   the connection with unread input: the system resets it. Its port. *)
let resetting_server () =
  let socket = Std_unix.socket PF_INET SOCK_STREAM 0 in
  Std_unix.bind socket (ADDR_INET (Std_unix.inet_addr_loopback, 0));
  Std_unix.listen socket 1;
  let port =
    match Std_unix.getsockname socket with
    | ADDR_INET (_, port) -> port
    | ADDR_UNIX _ -> failwith "resetting_server: unexpected address"
  in
  let (_ : Thread.t) =
    Thread.create
      (fun () ->
        let client, _ = Std_unix.accept socket in
        let (_ : int) = Std_unix.read client (Bytes.create 1000) 0 1000 in
        Std_unix.close client;
        Std_unix.close socket)
      ()
  in
  port

let () =
  let port = resetting_server () in
  let other_errors = ref [] in
  let result =
    Thread_safe.block_on_async_exn (fun () ->
        let uri = Uri.make ~scheme:"http" ~host:"127.0.0.1" ~port () in
        let body = Cohttp_async.Body.of_string (String.make 10_000_000 'a') in
        Clock.with_timeout (Core.Time_float.Span.of_sec 10.)
        @@ Monitor.try_with ~extract_exn:true
             ~rest:(`Call (fun exn -> other_errors := exn :: !other_errors))
             (fun () ->
               Cohttp_async.Client.post ~body uri >>= fun (_, body) ->
               Cohttp_async.Body.to_string body)
        >>= fun result ->
        (* The writer of the connection may fail after the call. *)
        Clock.after (Core.Time_float.Span.of_sec 0.5) >>| fun () -> result)
  in
  let fail message =
    Stdlib.print_endline ("FAIL " ^ message);
    Stdlib.exit 1
  in
  (match result with
  | `Result (Error (Failure message))
    when String.equal message "Connection closed by remote host" ->
      ()
  | `Result (Error exn) -> fail ("unexpected error: " ^ Exn.to_string exn)
  | `Result (Ok _) -> fail "the call succeeded"
  | `Timeout -> fail "the call did not end");
  List.iter !other_errors ~f:(fun exn ->
      fail ("error after the call: " ^ Exn.to_string exn))
