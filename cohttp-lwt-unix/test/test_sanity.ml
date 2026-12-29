open Lwt.Infix
open OUnit
open Cohttp_lwt_unix
open Cohttp_lwt_unix_test
module Body = Cohttp_lwt.Body
module IO = Cohttp_lwt_unix.Private.IO

let message = "Hello sanity!"
let chunk_body = [ "one"; ""; " "; "bar"; "" ]
let leak_repeat = 1024
let () = Debug.activate_debug ()
let () = Logs.set_level (Some Warning)

let server =
  List.map const
    [
      (* t *)
      Server.respond_string ~status:`OK ~body:message ();
      (* pipelined_chunk *)
      Server.respond ~status:`OK ~body:(Body.of_string "") ();
      Server.respond ~status:`OK ~body:(Body.of_string_list chunk_body) ();
      Server.respond ~status:`OK ~body:(Body.of_string "") ();
      (* pipelined_interleave *)
      Server.respond_string ~status:`OK ~body:"one" ();
      Server.respond_string ~status:`OK ~body:"two" ();
      Server.respond_string ~status:`OK ~body:"three" ();
      (* Massive chunked *)
      Server.respond ~status:`OK
        ~body:
          (let count = ref 0 in
           let chunk = String.make 64 '0' in
           `Stream
             (Lwt_stream.from_direct (fun () ->
                  if !count < 1000 then (
                    incr count;
                    Some chunk)
                  else None)))
        ();
    ]
  @ List.init (leak_repeat * 2) (fun i _ _ ->
      (* no leaks *)
      if i mod 2 = 0 then
        Server.respond_string ~status:`OK ~body:"" () >|= fun rsp ->
        `Response rsp
      else
        Server.respond_string ~status:`OK ~body:"no leak" () >|= fun rsp ->
        `Response rsp)
  (* pipelined_expert *)
  @ [
      (fun _ _ ->
        Lwt.return
          (`Expert
             (let headers =
                Http.(
                  Header.add_transfer_encoding (Header.init ()) Transfer.Chunked)
              in
              ( Http.Response.make ~headers (),
                fun _ic oc -> Lwt_io.write oc "8\r\nexpert 1\r\n0\r\n\r\n" ))));
      (fun _ _ ->
        Lwt.return
          (`Expert
             ( (* Alternatively, cohttp.response.make injects the Chunked encoding when no
                 encoding is already in the headers. *)
               Cohttp.Response.make (),
               fun ic oc ->
                 Lwt_io.write oc "8\r\nexpert 2\r\n0\r\n\r\n" >>= fun () ->
                 Lwt_io.flush oc >>= fun () ->
                 Cohttp_lwt_unix.Private.Input_channel.close ic )));
    ]
  |> response_sequence

let check_logs test () =
  let old = Logs.(warn_count () + err_count ()) in
  test () >|= fun () ->
  let new_errs = Logs.(warn_count () + err_count ()) - old in
  if new_errs > 0 then
    Fmt.failwith "Test produced %d log messages at level >= warn" new_errs

(* The handler does not read the request body. The connection is used again after
   a body that ends within the limit, and closed after a larger one. *)
let unread_body () =
  let limit = Cohttp.Request.Private.max_unread_body in
  let socket = Lwt_unix.(socket PF_INET SOCK_STREAM 0) in
  Lwt_unix.bind socket Unix.(ADDR_INET (inet_addr_loopback, 0)) >>= fun () ->
  Lwt_unix.listen socket 8;
  let address = Lwt_unix.getsockname socket in
  let callback _ _ _ = Server.respond_string ~status:`OK ~body:"ignored" () in
  let response =
    Printf.sprintf
      "HTTP/1.1 200 OK\r\ncontent-length: 7\r\nconnection: %s\r\n\r\nignored"
  in
  let stop, stopper = Lwt.wait () in
  let server =
    Server.create ~stop ~mode:(`TCP (`Socket socket)) (Server.make ~callback ())
  in
  let check requests expected =
    (* Reads until the server closes the connection. *)
    let exchange () =
      Lwt_io.with_connection address (fun (ic, oc) ->
          Lwt_io.write oc requests >>= fun () ->
          Lwt_io.flush oc >>= fun () -> Lwt_io.read ic)
    in
    Lwt_unix.with_timeout 5. exchange >|= fun responses ->
    assert_equal ~printer:(Printf.sprintf "%S")
      (String.concat "" (List.map response expected))
      responses
  in
  let post n =
    Printf.sprintf
      "POST / HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n%x\r\n%s\r\n" n
      (String.make n 'a')
  in
  Lwt.finalize
    (fun () ->
      check
        (post limit ^ "0\r\n\r\nGET / HTTP/1.1\r\nConnection: close\r\n\r\n")
        [ "keep-alive"; "close" ]
      >>= fun () -> check (post (limit + 1)) [ "close" ])
    (fun () ->
      Lwt.wakeup_later stopper ();
      server)

(* After an [`Expert] response, the next request is served only if the request
   and the response keep the connection alive. *)
let expert_connection_close () =
  let socket = Lwt_unix.(socket PF_INET SOCK_STREAM 0) in
  Lwt_unix.bind socket Unix.(ADDR_INET (inet_addr_loopback, 0)) >>= fun () ->
  Lwt_unix.listen socket 8;
  let address = Lwt_unix.getsockname socket in
  let paths = ref [] and conn_closed = ref 0 in
  let callback _ req _ =
    let path = Http.Request.resource req in
    paths := path :: !paths;
    let status, connection =
      match path with
      | "/close" -> (`OK, "close")
      | "/upgrade" -> (`Switching_protocols, "upgrade")
      | _ -> (`OK, "keep-alive")
    in
    let headers =
      Http.Header.of_list
        [ ("content-length", "0"); ("connection", connection) ]
    in
    Lwt.return
      (Http.Response.make ~status ~headers (), fun _ oc -> Lwt_io.flush oc)
  in
  let stop, stopper = Lwt.wait () in
  let server =
    Server.create ~stop
      ~mode:(`TCP (`Socket socket))
      (Server.make_expert ~conn_closed:(fun _ -> incr conn_closed) ~callback ())
  in
  let check first expected =
    paths := [];
    conn_closed := 0;
    let last = "GET /last HTTP/1.1\r\nConnection: close\r\n\r\n" in
    Lwt_unix.with_timeout 5. (fun () ->
        Lwt_io.with_connection address (fun (ic, oc) ->
            Lwt_io.write oc (first ^ last) >>= fun () ->
            Lwt_io.flush oc >>= fun () -> Lwt_io.read ic))
    >|= fun _ ->
    assert_equal ~msg:first ~printer:(String.concat " ") expected
      (List.rev !paths);
    assert_equal ~msg:"conn_closed" ~printer:string_of_int 1 !conn_closed
  in
  Lwt.finalize
    (fun () ->
      check "GET /a HTTP/1.1\r\n\r\n" [ "/a"; "/last" ] >>= fun () ->
      check "GET /a HTTP/1.0\r\nConnection: keep-alive\r\n\r\n"
        [ "/a"; "/last" ]
      >>= fun () ->
      check "GET /a HTTP/1.1\r\nConnection: close\r\n\r\n" [ "/a" ]
      >>= fun () ->
      check "GET /a HTTP/1.0\r\n\r\n" [ "/a" ] >>= fun () ->
      check "GET /close HTTP/1.1\r\n\r\n" [ "/close" ] >>= fun () ->
      check "GET /upgrade HTTP/1.1\r\n\r\n" [ "/upgrade" ])
    (fun () ->
      Lwt.wakeup_later stopper ();
      server)

let ts =
  Cohttp_lwt_unix_test.test_server_s server (fun uri ->
      let ctx = Lazy.force Cohttp_lwt_unix.Net.default_ctx in
      let t () =
        Client.get ~ctx uri >>= fun (_, body) ->
        body |> Body.to_string >|= fun body -> assert_equal body message
      in
      let pipelined_chunk () =
        let printer x = x in
        let body = String.concat "" chunk_body in
        let reqs =
          [
            (Request.make ~meth:`HEAD uri, `Empty);
            (Request.make ~meth:`GET uri, `Empty);
            (Request.make ~meth:`HEAD uri, `Empty);
          ]
        in
        let counter = ref 0 in
        Client.callv ~ctx uri (Lwt_stream.of_list reqs) >>= fun resps ->
        Lwt_stream.iter_s
          (fun (_, rbody) ->
            rbody |> Body.to_string >|= fun rbody ->
            (match !counter with
            | 0 | 2 -> assert_equal ~printer "" rbody
            | _ -> assert_equal ~printer body rbody);
            incr counter)
          resps
        >>= fun () ->
        assert_equal ~printer:string_of_int 3 !counter;
        Lwt.return_unit
      in
      let pipelined_interleave () =
        let r n =
          let uri = Uri.with_query' uri [ ("test", string_of_int n) ] in
          (Request.make uri, Body.empty)
        in
        let reqs, push = Lwt_stream.create () in
        push (Some (r 1));
        push (Some (r 2));
        Client.callv ~ctx uri reqs >>= fun resps ->
        let resps = Lwt_stream.map_s (fun (_, b) -> Body.to_string b) resps in
        Lwt_stream.fold
          (fun b i ->
            Logs.info (fun f -> f "Request %i\n" i);
            (match i with
            | 0 -> assert_equal b "one"
            | 1 ->
                assert_equal b "two";
                Logs.info (fun f -> f "Sending extra request");
                push (Some (r 3))
            | 2 ->
                assert_equal b "three";
                push None
            | x -> assert_failure ("Test failed with " ^ string_of_int x));
            succ i)
          resps 0
        >|= fun l -> assert_equal l 3
      in
      let massive_chunked () =
        Client.get ~ctx uri >>= fun (_resp, body) ->
        Body.to_string body >|= fun body ->
        assert_equal ~printer:string_of_int (1000 * 64) (String.length body)
      in
      let test_no_leak () =
        let stream =
          Array.init leak_repeat (fun _ -> uri) |> Lwt_stream.of_array
        in
        Lwt_stream.fold_s
          (fun uri () ->
            Client.head ~ctx uri >>= fun resp_head ->
            assert_equal (Response.status resp_head) `OK;
            Client.get ~ctx uri >>= fun (resp_get, body) ->
            assert_equal (Response.status resp_get) `OK;
            Body.drain_body body)
          stream ()
      in
      let expert_pipelined () =
        let printer x = x in
        Client.get ~ctx uri >>= fun (_rsp, body) ->
        Body.to_string body >>= fun body ->
        assert_equal ~printer "expert 1" body;
        Client.get ~ctx uri >>= fun (_rsp, body) ->
        Body.to_string body >|= fun body ->
        assert_equal ~printer "expert 2" body
      in
      [
        ("sanity test", check_logs t);
        ("pipelined chunk test", check_logs pipelined_chunk);
        ("pipelined with interleaving requests", check_logs pipelined_interleave);
        ("massive chunked", check_logs massive_chunked);
        ("no leaks on requests", check_logs test_no_leak);
        ("expert response", check_logs expert_pipelined);
        ("unread request body", check_logs unread_body);
        ("expert connection close", check_logs expert_connection_close);
      ])

let _ = ts |> run_async_tests |> Lwt_main.run
