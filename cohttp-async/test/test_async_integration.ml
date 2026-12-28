open Base
open Async_kernel
open OUnit
open Cohttp
open Cohttp_async_test
module Server = Cohttp_async.Server
module Client = Cohttp_async.Client
module Body = Cohttp_async.Body

let chunk_body = [ "one"; ""; " "; "bar"; "" ]
let large_string = String.make (Int.pow 2 16) 'A'
let response_bodies = [ "Testing"; "Foo bar" ]
let ok s = Server.respond `OK ~body:(Body.of_string s)
let chunk size = String.init ~f:(Fn.const 'X') size
let chunk_size = 33_000
let chunks = 3

let server =
  [
    (* empty_chunk *)
    const @@ Server.respond `OK ~body:(Body.of_string_list chunk_body);
    (* large response *)
    const @@ Server.respond_string large_string;
    (* large request *)
    (fun _ body ->
      body |> Body.to_string >>| String.length >>= fun len ->
      Server.respond_string (Int.to_string len) >>| response);
  ]
  (* pipelined_chunk *)
  @ (response_bodies |> List.map ~f:(Fn.compose const ok))
  (* large response chunked *)
  @ [
      (fun _ _ ->
        let body =
          let r, w = Pipe.create () in
          let chunk = chunk chunk_size in
          for _ = 0 to chunks - 1 do
            Pipe.write_without_pushback w chunk
          done;
          Pipe.close w;
          r
        in
        Server.respond_with_pipe ~code:`OK body >>| response);
      (* pipelined_expert *)
      expert (fun _ic oc ->
          Async_unix.Writer.write oc "8\r\nexpert 1\r\n0\r\n\r\n";
          Async_unix.Writer.flushed oc);
      expert (fun ic oc ->
          Async_unix.Writer.write oc "8\r\nexpert 2\r\n0\r\n\r\n";
          Async_unix.Writer.flushed oc >>= fun () -> Async_unix.Reader.close ic);
    ]
  |> response_sequence

let ts =
  test_server_s server (fun uri ->
      let headers = Header.init_with "connection" "close" in
      let empty_chunk () =
        Client.get ~headers uri >>= fun (_, body) ->
        body |> Body.to_string >>| fun body ->
        assert_equal body (String.concat ~sep:"" chunk_body)
      in
      let large_response () =
        Client.get ~headers uri >>= fun (_, body) ->
        body |> Body.to_string >>| fun body -> assert_equal body large_string
      in
      let large_request () =
        Client.post ~headers ~body:(Body.of_string large_string) uri
        >>= fun (_, body) ->
        body |> Body.to_string >>| fun s ->
        assert_equal (String.length large_string) (Int.of_string s)
      in
      let pipelined_chunk () =
        let printer x = x in
        let reqs =
          [
            (Request.make ~meth:`POST uri, Body.of_string "foo");
            (Request.make ~meth:`POST uri, Body.of_string "bar");
          ]
        in
        let body_q = response_bodies |> Queue.of_list in
        reqs |> Pipe.of_list |> Client.callv uri >>= fun responses ->
        responses |> Pipe.to_list >>= fun resps ->
        resps
        |> Deferred.List.iter ~how:`Sequential ~f:(fun (_resp, body) ->
            let expected_body = body_q |> Queue.dequeue_exn in
            body |> Body.to_string >>| fun body ->
            assert_equal ~printer expected_body body)
      in
      let large_chunked_response () =
        Client.get ~headers uri >>= fun (resp, body) ->
        assert_equal Cohttp.Transfer.Chunked (Response.encoding resp);
        body |> Body.to_string >>| String.length >>| fun len ->
        assert_equal ~printer:Int.to_string (chunk_size * chunks) len
      in
      let expert_pipelined () =
        let printer x = x in
        Client.get uri >>= fun (_rsp, body) ->
        Body.to_string body >>= fun body ->
        assert_equal ~printer "expert 1" body;
        Client.get ~headers uri >>= fun (_rsp, body) ->
        Body.to_string body >>| fun body ->
        assert_equal ~printer "expert 2" body
      in
      [
        ("empty chunk test", empty_chunk);
        ("large response", large_response);
        ("large request", large_request);
        ("pipelined chunk test", pipelined_chunk);
        ("large chunked response", large_chunked_response);
        ("expert response", expert_pipelined);
      ])

let span_ms ms = Core.Time_float.Span.of_ms ms

(* Reads a response head, or a request head, up to its empty line. *)
let rec read_head rd acc =
  Async_unix.Reader.read_line rd >>= function
  | `Eof | `Ok "" -> return (List.rev acc)
  | `Ok line -> read_head rd (line :: acc)

let expect_continue () =
  Server.create ~on_handler_error:`Raise
    Async_unix.Tcp.Where_to_listen.of_port_chosen_by_os (fun ~body _ _ ->
      Body.to_string body >>= Server.respond_string)
  >>= fun server ->
  let port = Server.listening_on server in
  Async_unix.Tcp.connect
    (Async_unix.Tcp.Where_to_connect.of_host_and_port
       { host = "127.0.0.1"; port })
  >>= fun (_, rd, wr) ->
  Async_unix.Writer.write wr
    "POST / HTTP/1.1\r\n\
     Host: h\r\n\
     Expect: 100-continue\r\n\
     Transfer-Encoding: chunked\r\n\
     Connection: close\r\n\
     \r\n";
  Async_unix.Clock.with_timeout (span_ms 5000.) (read_head rd [])
  >>= fun result ->
  assert_equal (`Result [ "HTTP/1.1 100 Continue" ]) result;
  Async_unix.Writer.write wr "3\r\nabc\r\n0\r\n\r\n";
  read_head rd [] >>= fun head ->
  assert_equal (Some "HTTP/1.1 200 OK") (List.hd head);
  Async_unix.Writer.close wr >>= fun () ->
  Async_unix.Reader.close rd >>= fun () ->
  let headers = Header.init_with "expect" "100-continue" in
  let uri = Uri.make ~scheme:"http" ~host:"127.0.0.1" ~port () in
  Client.post ~headers ~body:(Body.of_string "abc") uri >>= fun (res, body) ->
  assert_equal `OK (Http.Response.status res);
  Body.to_string body >>= fun echoed ->
  assert_equal "abc" echoed;
  Server.close server

let server_body_closed_early () =
  (* The body of the first request arrives after the handler has closed the
     body pipe and responded. It is read as a body and not as a request. *)
  let smuggled = "GET /smuggled HTTP/1.1\r\nHost: h\r\n\r\n" in
  let paths = ref [] in
  let errors = ref [] in
  Server.create
    ~on_handler_error:(`Call (fun _ e -> errors := e :: !errors))
    Async_unix.Tcp.Where_to_listen.of_port_chosen_by_os
    (fun ~body _ req ->
      paths := Uri.path (Request.uri req) :: !paths;
      Pipe.close_read (Body.to_pipe body);
      Server.respond_string "OK")
  >>= fun server ->
  let port = Server.listening_on server in
  Async_unix.Tcp.connect
    (Async_unix.Tcp.Where_to_connect.of_host_and_port
       { host = "127.0.0.1"; port })
  >>= fun (_, rd, wr) ->
  Async_unix.Writer.writef wr
    "POST /first HTTP/1.1\r\nHost: h\r\nContent-Length: %d\r\n\r\n"
    (String.length smuggled);
  read_head rd [] >>= fun _ ->
  Async_unix.Reader.really_read rd (Bytes.create 2) >>= fun _ ->
  Async_unix.Clock.after (span_ms 100.) >>= fun () ->
  Async_unix.Writer.write wr smuggled;
  Async_unix.Writer.write wr
    "GET /second HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n";
  Async_unix.Clock.with_timeout (span_ms 5000.) (Async_unix.Reader.contents rd)
  >>= fun _ ->
  Async_unix.Writer.close wr >>= fun () ->
  Server.close server >>| fun () ->
  assert_equal ~printer:Int.to_string 0 (List.length !errors);
  assert_equal ~printer:(String.concat ~sep:", ") [ "/first"; "/second" ]
    (List.rev !paths)

let unread_body_limit () =
  (* The handler does not read the request body. The connection is used again
     after a body that ends within the limit, and closed after a larger one. *)
  let limit = Request.Private.max_unread_body in
  Server.create ~on_handler_error:`Raise
    Async_unix.Tcp.Where_to_listen.of_port_chosen_by_os (fun ~body:_ _ _ ->
      Server.respond_string "OK")
  >>= fun server ->
  let port = Server.listening_on server in
  Async_unix.Tcp.connect
    (Async_unix.Tcp.Where_to_connect.of_host_and_port
       { host = "127.0.0.1"; port })
  >>= fun (_, rd, wr) ->
  Async_unix.Writer.set_raise_when_consumer_leaves wr false;
  let post n =
    Async_unix.Writer.write wr
      "POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n";
    read_head rd [] >>= fun head ->
    assert_equal (Some "HTTP/1.1 200 OK") (List.hd head);
    Async_unix.Reader.really_read rd (Bytes.create 2) >>| fun _ ->
    Async_unix.Writer.writef wr "%x\r\n%s\r\n" n (chunk n)
  in
  Async_unix.Clock.with_timeout (span_ms 5000.)
    ( post limit >>= fun () ->
      Async_unix.Writer.write wr "0\r\n\r\n";
      (* The server may hold one more chunk, of up to 32 KiB, in the pipe. *)
      post (limit + 0x8000 + 1) >>= fun () ->
      try_with (fun () -> Async_unix.Reader.contents rd) )
  >>= fun result ->
  Async_unix.Writer.close wr >>= fun () ->
  Server.close server >>| fun () ->
  match result with
  | `Result _ -> ()
  | `Timeout -> assert_failure "the server did not close the connection"

let client_body_closed_early () =
  (* The next request on a connection waits until the body of the previous
     response has been read, even if its pipe was closed early. *)
  Async_unix.Tcp.Server.create ~on_handler_error:`Ignore
    Async_unix.Tcp.Where_to_listen.of_port_chosen_by_os (fun _ rd wr ->
      read_head rd [] >>= fun _ ->
      Async_unix.Writer.write wr "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n";
      Async_unix.Writer.write wr "12345";
      Async_unix.Clock.after (span_ms 100.) >>= fun () ->
      Async_unix.Writer.write wr "67890";
      read_head rd [] >>= fun _ ->
      Async_unix.Writer.write wr "HTTP/1.1 200 OK\r\nContent-Length: 6\r\n\r\n";
      Async_unix.Writer.write wr "second";
      Async_unix.Writer.flushed wr)
  >>= fun server ->
  let port = Async_unix.Tcp.Server.listening_on server in
  let uri = Uri.make ~scheme:"http" ~host:"127.0.0.1" ~port () in
  Client.Connection.connect uri >>= fun conn ->
  Client.Connection.request conn (Request.make uri) >>= fun (_, body) ->
  let body = Body.to_pipe body in
  Pipe.read body >>= fun _ ->
  Pipe.close_read body;
  Async_unix.Clock.with_timeout (span_ms 5000.)
    ( Client.Connection.request conn (Request.make uri) >>= fun (_, body) ->
      Body.to_string body )
  >>= fun result ->
  Client.Connection.close conn >>= fun () ->
  Async_unix.Tcp.Server.close server >>| fun () ->
  match result with
  | `Result body -> assert_equal ~printer:Fn.id "second" body
  | `Timeout -> assert_failure "second request did not complete"

(* A call fails if the server sends interim responses without end. *)
let interim_limit () =
  Async_unix.Tcp.Server.create ~on_handler_error:`Ignore
    Async_unix.Tcp.Where_to_listen.of_port_chosen_by_os (fun _ _ wr ->
      Deferred.repeat_until_finished () (fun () ->
          Async_unix.Writer.write wr "HTTP/1.1 103 Early Hints\r\n\r\n";
          Deferred.any
            [
              (Async_unix.Writer.flushed wr >>| fun () -> `Repeat ());
              (Async_unix.Writer.consumer_left wr >>| fun () -> `Finished ());
            ]))
  >>= fun server ->
  let port = Async_unix.Tcp.Server.listening_on server in
  let uri = Uri.make ~scheme:"http" ~host:"127.0.0.1" ~port () in
  Async_unix.Clock.with_timeout (span_ms 5000.)
    (Monitor.try_with (fun () -> Client.get uri))
  >>= fun result ->
  Async_unix.Tcp.Server.close server >>| fun () ->
  match result with
  | `Result (Error _) -> ()
  | `Result (Ok _) -> assert_failure "the call succeeded"
  | `Timeout -> assert_failure "the call did not return"

let one_shot_body_closed_early () =
  let disconnected = Ivar.create () in
  Async_unix.Tcp.Server.create ~on_handler_error:`Raise
    Async_unix.Tcp.Where_to_listen.of_port_chosen_by_os (fun _ rd wr ->
      read_head rd [] >>= fun _ ->
      Async_unix.Writer.write wr
        "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n12345";
      Async_unix.Writer.flushed wr >>= fun () ->
      (* Do not send the rest. The client must close without draining. *)
      Async_unix.Reader.contents rd >>| fun _ -> Ivar.fill_exn disconnected ())
  >>= fun server ->
  let port = Async_unix.Tcp.Server.listening_on server in
  let uri = Uri.make ~scheme:"http" ~host:"127.0.0.1" ~port () in
  let errors = ref [] in
  Async_unix.Clock.with_timeout (span_ms 5000.)
    (Monitor.try_with
       ~rest:(`Call (fun exn -> errors := exn :: !errors))
       (fun () ->
         Client.get uri >>= fun (_, body) ->
         let pipe = Body.to_pipe body in
         Pipe.read pipe >>= function
         | `Eof -> assert_failure "missing body"
         | `Ok _ ->
             Pipe.close_read pipe;
             Ivar.read disconnected))
  >>= fun result ->
  Async_unix.Tcp.Server.close server >>= fun () ->
  Async_unix.Scheduler.yield () >>| fun () ->
  match (result, !errors) with
  | `Timeout, _ -> assert_failure "client did not close the socket"
  | `Result (Error exn), _ | _, exn :: _ -> raise exn
  | `Result (Ok ()), [] -> ()

let head_without_body () =
  Async_unix.Tcp.Server.create ~on_handler_error:`Raise
    Async_unix.Tcp.Where_to_listen.of_port_chosen_by_os (fun _ rd wr ->
      read_head rd [] >>= fun _ ->
      Async_unix.Writer.write wr "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n";
      Async_unix.Writer.flushed wr)
  >>= fun server ->
  let port = Async_unix.Tcp.Server.listening_on server in
  let uri = Uri.make ~scheme:"http" ~host:"127.0.0.1" ~port () in
  Async_unix.Clock.with_timeout (span_ms 5000.)
    (Client.call `HEAD uri >>= fun (_, body) -> Body.to_string body)
  >>= fun result ->
  Async_unix.Tcp.Server.close server >>| fun () ->
  assert_equal (`Result "") result

let body_closed_early =
  [
    ("one-shot response closed early", one_shot_body_closed_early);
    ("HEAD length is metadata", head_without_body);
    ("interim response limit", interim_limit);
    ("expect continue", expect_continue);
    ("server request body closed early", server_body_closed_early);
    ("unread request body limit", unread_body_limit);
    ("client response body closed early", client_body_closed_early);
  ]
  |> Deferred.List.map ~how:`Sequential ~f:(fun (name, test) ->
      try_with test >>| fun res ->
      name >:: fun () -> match res with Ok () -> () | Error exn -> raise exn)
  >>| fun tests -> "Body closed early" >::: tests

let () =
  ts
  >>= (fun ts -> body_closed_early >>| fun bc -> "All" >::: [ ts; bc ])
  |> run_async_tests
  >>= (fun _ -> Async_unix.Shutdown.exit 0)
  |> don't_wait_for;
  Core.never_returns (Async_unix.Scheduler.go ())
