open Lwt.Syntax

let expected_response = "shutdown received"

(* The chunks of the stream of /stream: an empty one must not end the body. *)
let stream_chunks = [ "bo"; ""; "dy" ]

let http_server =
  let module Context = Cohttp_server_lwt_unix.Context in
  let module Body = Cohttp_server_lwt_unix.Body in
  Cohttp_server_lwt_unix.create (fun ctx ->
      let* () = Context.discard_body ctx in
      let req = Context.request ctx in
      let resp = Http.Response.make () in
      match Http.Request.resource req with
      | "/shutdown" -> Context.respond ctx resp (Body.string expected_response)
      | "/chunked" ->
          Context.respond ctx resp
            (Body.string ~encoding:Body.Encoding.chunked "body")
      | "/stream" ->
          let chunks = ref stream_chunks in
          let next () =
            match !chunks with
            | [] -> Lwt.return_none
            | base :: rest ->
                chunks := rest;
                Lwt.return_some
                  { Body.Substring.base; pos = 0; len = String.length base }
          in
          Context.respond ctx resp (Body.stream next)
      | _ -> assert false)

let fname = "test-lwt-unix"
let delete_socket () = try Unix.unlink fname with Unix.Unix_error _ -> ()

let server () =
  delete_socket ();
  let sockaddr = Unix.ADDR_UNIX fname in
  Lwt_io.establish_server_with_client_address sockaddr (fun _ conn ->
      Cohttp_server_lwt_unix.handle_connection http_server conn)

let client server =
  let ctx =
    let resolver =
      Resolver_lwt.init
        ~service:(fun _ ->
          Lwt.return_some { Resolver.name = "http"; port = 80; tls = false })
        ~rewrites:
          [ ("localhost", fun _ _ -> Lwt.return (`Unix_domain_socket fname)) ]
        ()
    in
    Cohttp_lwt_unix.Net.init ~resolver ()
  in
  (* Fails with [Lwt_unix.Timeout] if the client does not find the end of the
     body. *)
  let get path =
    let uri = Uri.of_string ("http://localhost" ^ path) in
    Lwt_unix.with_timeout 5. (fun () ->
        let* _, body = Cohttp_lwt_unix.Client.call ~ctx `GET uri in
        Cohttp_lwt.Body.to_string body)
  in
  (* Chunked responses end with the last chunk. *)
  let* body = get "/chunked" in
  assert (String.equal body "body");
  let* body = get "/stream" in
  assert (String.equal body "body");
  let* body = get "/shutdown" in
  assert (String.equal body expected_response);
  Lwt_io.shutdown_server server

(* A request larger than the 16 KiB input buffer is rejected. Without the
   check the read loop spins without yielding, so an alarm bounds it. *)
let header_larger_than_buffer () =
  let request = "GET / HTTP/1.1\r\nx: " ^ String.make 20_000 'y' ^ "\r\n\r\n" in
  let ic = Lwt_io.of_bytes ~mode:Lwt_io.input (Lwt_bytes.of_string request) in
  let oc = Lwt_io.of_bytes ~mode:Lwt_io.output (Lwt_bytes.create 4096) in
  Sys.set_signal Sys.sigalrm
    (Sys.Signal_handle
       (fun _ ->
         prerr_endline "reading a request larger than the buffer never ended";
         exit 1));
  ignore (Unix.alarm 10);
  let+ () = Cohttp_server_lwt_unix.handle_connection http_server (ic, oc) in
  ignore (Unix.alarm 0)

(* Cancelling the connection does not cancel the handler. *)
let test_cancel () =
  let started, start = Lwt.wait () in
  let task, finish = Lwt.task () in
  let ended = ref false in
  let server =
    Cohttp_server_lwt_unix.create (fun _ ->
        Lwt.wakeup_later start ();
        let+ () = task in
        ended := true)
  in
  let input = Lwt_bytes.of_string "GET / HTTP/1.1\r\n\r\n" in
  let ic = Lwt_io.of_bytes ~mode:Lwt_io.input input in
  let oc = Lwt_io.of_bytes ~mode:Lwt_io.output (Lwt_bytes.create 100) in
  let connection = Cohttp_server_lwt_unix.handle_connection server (ic, oc) in
  let+ () = started in
  Lwt.cancel connection;
  Lwt.wakeup finish ();
  assert !ended

(* Request bodies are sent as raw bytes, so that malformed bodies and
   bytes following them reach the server unchanged. *)

let raw_fname = "test-lwt-unix-raw"

let delete_raw_socket () =
  try Unix.unlink raw_fname with Unix.Unix_error _ -> ()

(* Requests whose body the handler of [raw_server] has read, and the number
   of attempts to read one that have finished. *)
let read_bodies = ref []
let reads_finished = ref 0
let read_finished = Lwt_condition.create ()

let rec wait_for_read () =
  if !reads_finished > 0 then Lwt.return_unit
  else
    let* () = Lwt_condition.wait read_finished in
    wait_for_read ()

let raw_server () =
  delete_raw_socket ();
  let http_server =
    let module Context = Cohttp_server_lwt_unix.Context in
    Cohttp_server_lwt_unix.create
      ~on_exn:(fun _ -> ())
      (fun ctx ->
        let resource = Http.Request.resource (Context.request ctx) in
        let* body =
          Lwt.finalize
            (fun () ->
              let+ body = Context.read_body ctx in
              read_bodies := (resource ^ ":" ^ body) :: !read_bodies;
              body)
            (fun () ->
              incr reads_finished;
              Lwt_condition.broadcast read_finished ();
              Lwt.return_unit)
        in
        Context.respond ctx (Http.Response.make ())
          (Cohttp_server_lwt_unix.Body.string (resource ^ ":" ^ body)))
  in
  Lwt_io.establish_server_with_client_address (Unix.ADDR_UNIX raw_fname)
    (fun _ conn -> Cohttp_server_lwt_unix.handle_connection http_server conn)

let raw_request input =
  let fd = Lwt_unix.socket Unix.PF_UNIX Unix.SOCK_STREAM 0 in
  let* () = Lwt_unix.connect fd (Unix.ADDR_UNIX raw_fname) in
  let ic = Lwt_io.of_fd ~mode:Lwt_io.input fd in
  let oc = Lwt_io.of_fd ~mode:Lwt_io.output fd in
  let* () = Lwt_io.write oc input in
  let* () = Lwt_io.flush oc in
  Lwt_unix.shutdown fd Unix.SHUTDOWN_SEND;
  let* output = Lwt_io.read ic in
  let+ () = Lwt_unix.close fd in
  output

let contains s sub =
  let n = String.length sub in
  let rec loop i =
    i + n <= String.length s && (String.sub s i n = sub || loop (i + 1))
  in
  loop 0

let chunked_request ?(path = "/echo") body =
  "POST " ^ path ^ " HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n" ^ body

let test_chunked_body () =
  let large = String.make 10000 'x' in
  let input =
    chunked_request
      (Printf.sprintf "5\r\nhello\r\n%x;ext=1\r\n%s\r\n0\r\nTrailer: t\r\n\r\n"
         (String.length large) large)
    ^ "GET /next HTTP/1.1\r\nConnection: close\r\n\r\n"
  in
  let+ output = raw_request input in
  assert (contains output ("/echo:hello" ^ large));
  assert (contains output "/next:")

let check_invalid_body input =
  read_bodies := [];
  reads_finished := 0;
  let* output = raw_request input in
  let+ () = wait_for_read () in
  assert (not (contains output "200 OK"));
  assert (!read_bodies = [])

let test_fixed_body () =
  let request length =
    Printf.sprintf "POST /echo HTTP/1.1\r\nContent-Length: %Ld\r\n\r\nabc"
      length
  in
  let* output = raw_request (request 3L) in
  assert (contains output "/echo:abc");
  let* () = check_invalid_body (request 4L) in
  check_invalid_body (request (Int64.succ (Int64.of_int max_int)))

let test_invalid_chunked_body () =
  let smuggled = "GET /smuggled HTTP/1.1\r\nConnection: close\r\n\r\n" in
  let large_trailers =
    String.concat "" (List.init 3000 (fun _ -> "x: y\r\n"))
  in
  Lwt_list.iter_s
    (fun body -> check_invalid_body (chunked_request body))
    [
      "5\r\nhello\r\n" ^ smuggled;
      "5\r\nhelloXX\r\n0\r\n\r\n" ^ smuggled;
      "zz\r\nhello\r\n0\r\n\r\n" ^ smuggled;
      "\r\n\r\n" ^ smuggled;
      "5\r\nhello\r\n;a\r\n\r\n" ^ smuggled;
      "1_0\r\n0123456789abcdef\r\n0\r\n\r\n" ^ smuggled;
      "5\r\nhel";
      "5\r\nhello\r\n";
      "0\r\n";
      "0\r\n" ^ large_trailers ^ "\r\n";
    ]

exception Handler_failure

(* The path of a request says what its handler does. *)
let handler ctx =
  let module Context = Cohttp_server_lwt_unix.Context in
  let module Body = Cohttp_server_lwt_unix.Body in
  let path = Http.Request.resource (Context.request ctx) in
  let respond ?headers body =
    Context.respond ctx (Http.Response.make ?headers ()) body
  in
  let respond_string ?headers s =
    respond ?headers (Body.string (path ^ ":" ^ s))
  in
  let read_and_respond () =
    let* body = Context.read_body ctx in
    respond_string body
  in
  let chunk = { Body.Substring.base = "chunk"; pos = 0; len = 5 } in
  (* A response of one chunk, and then [next]. *)
  let respond_stream next =
    let started = ref false in
    respond
      (Body.stream (fun () ->
           if !started then next ()
           else (
             started := true;
             Lwt.return_some chunk)))
  in
  let fail () = Lwt.fail Handler_failure in
  let ignore_failure f = Lwt.catch f (fun _ -> Lwt.return_unit) in
  match path with
  | "/unread" -> respond_string ""
  | "/late" ->
      let* () = Lwt.pause () in
      read_and_respond ()
  | "/after" ->
      let* () = respond_string "" in
      let* () = Lwt.pause () in
      Context.discard_body ctx
  | "/close" ->
      respond_string ""
        ~headers:(Http.Header.of_list [ ("connection", "close") ])
  | "/caught" -> Lwt.catch read_and_respond (fun _ -> respond_string "caught")
  | "/ignored" -> ignore_failure read_and_respond
  | "/detached" ->
      let+ () = ignore_failure read_and_respond in
      Lwt.async (fun () ->
          respond_stream (fun () ->
              let+ () = Lwt.pause () in
              None))
  | "/read-twice" ->
      Lwt.catch read_and_respond (fun _ -> Context.discard_body ctx)
  | "/fail" -> fail ()
  | "/fail-after" ->
      let* () = respond_string "" in
      fail ()
  | "/fail-stream" -> respond_stream fail
  | "/ignore-stream" -> ignore_failure (fun () -> respond_stream fail)
  | "/second-answer" ->
      Lwt.catch
        (fun () -> respond_stream fail)
        (fun _ -> respond_string "second")
  | "/answered-twice" ->
      let* () = respond_string "first" in
      respond_string "second"
  | "/answered-later" ->
      Lwt.async (fun () ->
          let* () = Lwt.pause () in
          respond_string "");
      Lwt.return_unit
  | "/timeout" ->
      let timeout = Lwt.pause () in
      Lwt.pick [ respond_stream (fun () -> fst (Lwt.task ())); timeout ]
  | _ -> read_and_respond ()

(* The result of [f], and the exceptions that go to
   [Lwt.async_exception_hook]. *)
let with_hook f =
  let hook = !Lwt.async_exception_hook in
  let errors = ref [] in
  (Lwt.async_exception_hook := fun exn -> errors := exn :: !errors);
  let+ result =
    Lwt.finalize f (fun () ->
        Lwt.async_exception_hook := hook;
        Lwt.return_unit)
  in
  (result, !errors)

(* What [handler] answers to [input]. *)
let converse ?on_exn input =
  let ic = Lwt_io.of_bytes ~mode:Lwt_io.input (Lwt_bytes.of_string input) in
  let output = Buffer.create 100 in
  let oc =
    Lwt_io.make ~mode:Lwt_io.output (fun bytes pos len ->
        Buffer.add_string output
          (Lwt_bytes.to_string (Lwt_bytes.proxy bytes pos len));
        Lwt.return len)
  in
  let server = Cohttp_server_lwt_unix.create ?on_exn handler in
  let+ () =
    Lwt_unix.with_timeout 5. (fun () ->
        Cohttp_server_lwt_unix.handle_connection server (ic, oc))
  in
  Buffer.contents output

let test_handlers () =
  let get path = Printf.sprintf "GET %s HTTP/1.1\r\n\r\n" path in
  (* With an unread "a b", what follows is not a valid request. *)
  let post ?(body = "a b") path =
    Printf.sprintf "POST %s HTTP/1.1\r\nContent-Length: %d\r\n\r\n%s" path
      (String.length body) body
  in
  let invalid path = chunked_request ~path "zz\r\n" in
  (* Each request is followed by one for /next, answered if the connection goes
     on. *)
  let check (request, answered, next, errors) =
    let+ output, actual_errors =
      with_hook (fun () -> converse (request ^ get "/next"))
    in
    if
      not
        (contains output answered
        && contains output "/next:" = next
        (* Without an answer, a chunked response has no end. *)
        && (answered <> "" || not (contains output "\r\n0\r\n\r\n"))
        && (not (contains output ":second"))
        && actual_errors = errors)
    then (
      Printf.eprintf "request: %S\nresponse: %S\nerrors: %s\n%!"
        (String.sub request 0 (min 100 (String.length request)))
        output
        (String.concat ", " (List.map Printexc.to_string actual_errors));
      exit 1)
  in
  let goes_on = true and closed = false in
  let failed = [ Handler_failure ] in
  let body length = String.make length 'x' in
  Lwt_list.iter_s check
    [
      (get "/unread", "/unread:", goes_on, []);
      (post "/unread", "/unread:", goes_on, []);
      (post "/unread" ~body:(body 0x40000), "/unread:", goes_on, []);
      (post "/unread" ~body:(body 0x40001), "/unread:", closed, []);
      (invalid "/unread", "/unread:", closed, []);
      (post "/late", "/late:a b", goes_on, []);
      (post "/after", "/after:", goes_on, []);
      (post "/close", "/close:", closed, []);
      (invalid "/read", "", closed, []);
      (invalid "/late", "", closed, []);
      (invalid "/read-twice", "", closed, []);
      (invalid "/caught", "/caught:caught", closed, []);
      (invalid "/ignored", "", closed, []);
      (invalid "/detached", "chunk\r\n0\r\n\r\n", closed, []);
      (get "/fail", "", closed, failed);
      (get "/fail-after", "/fail-after:", goes_on, failed);
      (get "/fail-stream", "", closed, failed);
      (get "/ignore-stream", "", closed, []);
      (get "/second-answer", "", closed, failed);
      ( get "/answered-twice",
        "/answered-twice:first",
        goes_on,
        [ Invalid_argument "The request has already been answered" ] );
      (get "/answered-later", "/answered-later:", goes_on, []);
      (get "/timeout", "", closed, []);
    ]

(* [on_exn] gets all the failures of a handler. What it raises goes to the
   hook. *)
let test_on_exn () =
  let requests =
    [ chunked_request ~path:"/read" "zz\r\n"; "GET /fail HTTP/1.1\r\n\r\n" ]
  in
  Lwt_list.iter_s
    (fun request ->
      let calls = ref 0 in
      let on_exn (_ : exn) =
        incr calls;
        raise Exit
      in
      let+ (_ : string), errors =
        with_hook (fun () -> converse ~on_exn request)
      in
      assert (!calls = 1);
      assert (errors = [ Exit ]))
    requests

(* The connection ends once the response is written, even to a slow client: the
   caller then closes the socket. *)
let test_slow_client () =
  let request = "GET /close HTTP/1.1\r\n\r\n" in
  let ic = Lwt_io.of_bytes ~mode:Lwt_io.input (Lwt_bytes.of_string request) in
  let writable, set_writable = Lwt.wait () in
  let oc =
    Lwt_io.make ~mode:Lwt_io.output (fun _ _ len ->
        let+ () = writable in
        len)
  in
  let server = Cohttp_server_lwt_unix.create handler in
  let connection = Cohttp_server_lwt_unix.handle_connection server (ic, oc) in
  let* () = Lwt.pause () in
  let* () = Lwt.pause () in
  let waits = Lwt.is_sleeping connection in
  Lwt.wakeup_later set_writable ();
  let+ () = connection in
  assert waits

(* A client that ends its input in the middle of a request body can still get a
   response. *)
let test_cut_body () =
  delete_raw_socket ();
  let server = Cohttp_server_lwt_unix.create handler in
  let* lwt_server =
    Lwt_io.establish_server_with_client_address (Unix.ADDR_UNIX raw_fname)
      (fun _ conn -> Cohttp_server_lwt_unix.handle_connection server conn)
  in
  let* output =
    Lwt_unix.with_timeout 5. (fun () ->
        raw_request "POST /caught HTTP/1.1\r\nContent-Length: 10\r\n\r\nabc")
  in
  assert (contains output "/caught:caught");
  Lwt_io.shutdown_server lwt_server

(* The network fails while the server waits for a request. *)
let test_read_error () =
  let ic =
    Lwt_io.make ~mode:Lwt_io.input (fun _ _ _ ->
        Lwt.fail (Unix.Unix_error (Unix.ETIMEDOUT, "read", "")))
  in
  let oc = Lwt_io.of_bytes ~mode:Lwt_io.output (Lwt_bytes.create 100) in
  let server = Cohttp_server_lwt_unix.create handler in
  let+ () = Cohttp_server_lwt_unix.handle_connection server (ic, oc) in
  assert (Lwt_io.is_closed ic)

let raw_tests () =
  let* server = raw_server () in
  let* () = test_fixed_body () in
  let* () = test_chunked_body () in
  let* () = test_invalid_chunked_body () in
  Lwt_io.shutdown_server server

let () =
  at_exit delete_socket;
  at_exit delete_raw_socket;
  Lwt_main.run
    (let* () = header_larger_than_buffer () in
     let* () = test_cancel () in
     let* server = server () in
     let* () = client server in
     let* () = raw_tests () in
     let* () = test_handlers () in
     let* () = test_on_exn () in
     let* () = test_slow_client () in
     let* () = test_cut_body () in
     test_read_error ())
