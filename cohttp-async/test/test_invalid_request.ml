(* A request that the server cannot read closes its connection, and does not
   reach [on_handler_error], which often ends the program. *)

(* [Unix] of the unix library, which [Async] hides. *)
module Std_unix = Unix
open Base
open Async

(* /ignore and /endless answer without reading the body, /echo while it reads it,
   and other requests after it. /expert reads the rest of the input,
   but not the body. *)
let handler ~body _ request =
  let respond response = response >>| fun response -> `Response response in
  match Http.Request.resource request with
  | "/ignore" -> respond (Cohttp_async.Server.respond_string "ignored")
  | "/endless" ->
      let next () =
        Scheduler.yield () >>| fun () -> Some (String.make 100_000 'x', ())
      in
      respond
        (Cohttp_async.Server.respond_with_pipe (Pipe.unfold ~init:() ~f:next))
  | "/expert" ->
      let write reader writer =
        Reader.contents reader >>| fun input ->
        Writer.write writer ("expert " ^ input)
      in
      return (`Expert (Http.Response.make (), write))
  | "/echo" -> respond (Cohttp_async.Server.respond ~body `OK)
  | _ ->
      Cohttp_async.Body.to_string body >>= fun body ->
      respond (Cohttp_async.Server.respond_string ("read " ^ body))

let connect port =
  let socket = Std_unix.socket PF_INET SOCK_STREAM 0 in
  Std_unix.connect socket (ADDR_INET (Std_unix.inet_addr_loopback, port));
  socket

let send socket s =
  let (_ : int) = Std_unix.write_substring socket s 0 (String.length s) in
  ()

type end_of_input = After_request | During_answer

(* What the server answers to [request], and to [late] a bit later, until it
   closes the connection. *)
let exchange_with ?late end_of_input port request =
  let buffer = Bytes.create 100_000 in
  let received = Buffer.create 1000 in
  let receive socket =
    match Std_unix.read socket buffer 0 (Bytes.length buffer) with
    | 0 -> false
    | n ->
        Buffer.add_subbytes received buffer ~pos:0 ~len:n;
        true
    | exception Std_unix.Unix_error (ECONNRESET, _, _) -> false
    | exception Std_unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) ->
        Buffer.add_string received "(not closed)";
        false
  in
  let rec receive_all socket = if receive socket then receive_all socket in
  In_thread.run (fun () ->
      let socket = connect port in
      Std_unix.setsockopt_float socket SO_RCVTIMEO 5.;
      send socket request;
      Option.iter late ~f:(fun late ->
          Std_unix.sleepf 0.1;
          send socket late);
      (match end_of_input with
      | After_request -> ()
      | During_answer ->
          let (_ : bool) = receive socket in
          ());
      (* The server may have closed the connection already. *)
      (try Std_unix.shutdown socket SHUTDOWN_SEND
       with Std_unix.Unix_error (ENOTCONN, _, _) -> ());
      receive_all socket;
      Std_unix.close socket;
      Buffer.contents received)

let exchange = exchange_with After_request

(* A client that sends [request], then resets the connection. *)
let reset port request =
  In_thread.run (fun () ->
      let socket = connect port in
      Std_unix.setsockopt_optint socket SO_LINGER (Some 0);
      send socket request;
      (* Let the server read the request, and wait for more. *)
      Std_unix.sleepf 0.1;
      Std_unix.close socket;
      Std_unix.sleepf 0.1;
      "")

let post ?(path = "/") fields body =
  "POST " ^ path ^ " HTTP/1.1\r\n" ^ fields ^ "\r\n\r\n" ^ body

let cut ?path () = post ?path "Content-Length: 10" "abc"
let chunked body = post "Transfer-Encoding: chunked" body
let next = "GET /next HTTP/1.1\r\n\r\n"

(* A server that closes the writer itself after [handler], as Conduit_async does
   with TLS. An error during this time also reaches [on_handler_error]. *)
let create_closing ~on_handler_error handler =
  Tcp.Server.create ~on_handler_error Tcp.Where_to_listen.of_port_chosen_by_os
    (fun address reader writer ->
      Monitor.protect
        (fun () ->
          Cohttp_async.Server.Expert.create_with_response_action handler address
            reader writer)
        ~finally:(fun () -> Writer.close writer))

let () =
  let failures = ref [] in
  let fail name message = failures := (name ^ ": " ^ message) :: !failures in
  let check port errors (name, client, request, expected) =
    client port request >>= fun received ->
    (* The error may reach the server after the end of the connection. *)
    Clock.after (Core.Time_float.Span.of_ms 20.) >>| fun () ->
    if not (expected received) then fail name (String.prefix received 200);
    List.iter !errors ~f:(fun exn -> fail name (Exn.to_string exn));
    errors := []
  in
  let is_empty = String.is_empty in
  let answers body received =
    String.is_prefix received ~prefix:"HTTP/1.1 200 OK"
    && String.is_suffix received ~suffix:body
  in
  Thread_safe.block_on_async_exn (fun () ->
      let errors = ref [] in
      let on_handler_error = `Call (fun _ exn -> errors := exn :: !errors) in
      Cohttp_async.Server.create_expert ~on_handler_error
        Tcp.Where_to_listen.of_port_chosen_by_os handler
      >>= fun server ->
      create_closing ~on_handler_error handler >>= fun closing_server ->
      let exchange_closing port request =
        exchange_with During_answer port request >>= fun received ->
        Tcp.Server.close closing_server >>= fun () ->
        Tcp.Server.close_finished_and_handlers_determined closing_server
        >>| fun () -> received
      in
      check
        (Tcp.Server.listening_on closing_server)
        errors
        ( "cut body, endless",
          exchange_closing,
          cut ~path:"/endless" (),
          String.is_prefix ~prefix:"HTTP/1.1 200 OK" )
      >>= fun () ->
      Deferred.List.iter ~how:`Sequential
        ~f:(check (Cohttp_async.Server.listening_on server) errors)
        [
          ( "valid body",
            exchange,
            chunked "3\r\nabc\r\n0\r\n\r\n",
            answers "read abc" );
          ("cut body", exchange, cut (), is_empty);
          ( "cut body, ignored",
            exchange,
            cut ~path:"/ignore" (),
            answers "ignored" );
          ( "cut body, echo",
            exchange,
            cut ~path:"/echo" (),
            answers "\r\nabc\r\n" );
          ("cut chunked body", exchange, chunked "3\r\nabc\r\n", is_empty);
          ( "invalid chunk size",
            exchange,
            chunked ("zz\r\n\r\n" ^ next),
            is_empty );
          ( "long chunk line",
            exchange,
            chunked (String.make 20_000 '1'),
            is_empty );
          ("reset during the body", reset, cut (), is_empty);
          ("reset during the head", reset, "GET / HTTP/1.1\r\nHost:", is_empty);
          ("cut head", exchange, "GET / HTTP/1.1\r\nHost:", is_empty);
          ( "large head",
            exchange,
            "GET / HTTP/1.1\r\nx: " ^ String.make 20_000 'y' ^ "\r\n\r\n",
            is_empty );
          ( "input, expert",
            exchange,
            "GET /expert HTTP/1.1\r\n\r\ninput",
            answers "expert input" );
          ( "late body, expert",
            exchange_with ~late:"abcinput" After_request,
            post ~path:"/expert" "Content-Length: 3" "",
            answers "\r\n\r\nexpert input" );
          ("cut body, expert", exchange, cut ~path:"/expert" (), is_empty);
          ("after the others", exchange, next, answers "read ");
        ]);
  List.iter (List.rev !failures) ~f:(fun failure ->
      Stdlib.print_endline ("FAIL " ^ failure));
  if not (List.is_empty !failures) then Stdlib.exit 1
