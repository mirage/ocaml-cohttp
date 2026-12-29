let () =
  Logs.set_level ~all:true @@ Some Logs.Debug;
  Logs.set_reporter (Logs_fmt.reporter ())

(* Every 8 bytes name their own offset, so a byte that arrives in the
   wrong place says where it came from. *)
let big_body =
  String.concat "" (List.init 400 (fun i -> Printf.sprintf "%07d|" i))

(* The connection of the last request, and those given to [conn_closed]. *)
let last = ref None
let closed = ref []
let conn_closed (_, id) = closed := id :: !closed

let check_conn_closed () =
  let is_last id =
    Option.fold !last ~none:false ~some:(fun last ->
        Cohttp.Connection.compare id last = 0)
  in
  Alcotest.(check int)
    "conn_closed" 1
    (List.length (List.filter is_last !closed))

let handler _conn request body =
  match Http.Request.resource request with
  | "/" -> Cohttp_eio.Server.respond_string ~status:`OK ~body:"root" ()
  | "/stream" ->
      let body = Eio_mock.Flow.make "streaming body" in
      let () =
        Eio_mock.Flow.on_read body
          [ `Return "Hello"; `Yield_then (`Return "World") ]
      in
      Cohttp_eio.Server.respond ~status:`OK ~body ()
  | "/post" -> Cohttp_eio.Server.respond ~status:`OK ~body ()
  | "/ignore" -> Cohttp_eio.Server.respond_string ~status:`OK ~body:"ignored" ()
  | "/close" ->
      Cohttp_eio.Server.respond_string
        ~headers:(Http.Header.init_with "connection" "close")
        ~status:`OK ~body:"closed" ()
  | "/headers" ->
      let field = String.make 8200 'a' in
      let headers = Http.Header.of_list [ ("a", field); ("b", field) ] in
      Cohttp_eio.Server.respond_string ~headers ~status:`OK ~body:"" ()
  | "/large-body" ->
      Cohttp_eio.Server.respond_string ~status:`OK ~body:(String.make 20000 'b')
        ()
  | "/big" ->
      Cohttp_eio.Server.respond ~status:`OK
        ~body:(Eio.Flow.string_source big_body)
        ()
  | _ -> Cohttp_eio.Server.respond_string ~status:`Not_found ~body:"" ()

let expert status connection =
  let headers = Http.Header.init_with "connection" connection in
  `Expert
    ( Http.Response.make ~status ~headers (),
      fun _ oc -> Eio.Buf_write.string oc "expert" )

let callback ((_, id) as conn) request body =
  last := Some id;
  match Http.Request.resource request with
  | "/expert" -> expert `OK "close"
  | "/upgrade" -> expert `Switching_protocols "upgrade"
  | _ -> `Response (handler conn request body)

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let socket =
    Eio.Net.listen env#net ~sw ~backlog:128
      (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  in
  let addr = Eio.Net.listening_addr socket in
  let () =
    let server =
      Cohttp_eio.Server.make_response_action ~conn_closed ~callback ()
    in
    Eio.Fiber.fork_daemon ~sw @@ fun () ->
    let () = Cohttp_eio.Server.run socket server ~on_error:raise in
    `Stop_daemon
  in
  let test_case name f =
    let f () =
      let socket = Eio.Net.connect ~sw env#net addr in
      f socket
    in
    Alcotest.test_case name `Quick f
  in
  let interim_response () =
    let socket = Eio_mock.Flow.make "interim responses" in
    Eio_mock.Flow.on_read socket
      [
        `Return
          "HTTP/1.1 100 Continue\r\n\
           \r\n\
           HTTP/1.1 103 Early Hints\r\n\
           \r\n\
           HTTP/1.1 200 OK\r\n\
           Content-Length: 3\r\n\
           \r\n\
           abc";
      ];
    let client = Cohttp_eio.Client.make_generic (fun ~sw:_ _ -> socket) in
    let res, body =
      Cohttp_eio.Client.get ~sw client (Uri.of_string "http://localhost/")
    in
    Alcotest.(check int)
      "final status" 200
      (Cohttp.Code.code_of_status (Http.Response.status res));
    Alcotest.(check string)
      "final body" "abc"
      Eio.Buf_read.(of_flow ~max_size:1024 body |> take_all)
  in
  let interim_limit () =
    let get n =
      let socket = Eio_mock.Flow.make "many interim responses" in
      let responses =
        List.init n (fun _ -> "HTTP/1.1 103 Early Hints\r\n\r\n")
        @ [ "HTTP/1.1 200 OK\r\nContent-Length: 0\r\n\r\n" ]
      in
      Eio_mock.Flow.on_read socket [ `Return (String.concat "" responses) ];
      let client = Cohttp_eio.Client.make_generic (fun ~sw:_ _ -> socket) in
      ignore
        (Cohttp_eio.Client.get ~sw client (Uri.of_string "http://localhost/"))
    in
    get 100;
    Alcotest.check_raises "limit" (Failure "Too many interim responses")
      (fun () -> get 101)
  in
  let line_endings () =
    let get segments =
      let socket = Eio_mock.Flow.make "line endings" in
      Eio_mock.Flow.on_read socket
        (List.map (fun s -> `Return s) segments @ [ `Raise End_of_file ]);
      let client = Cohttp_eio.Client.make_generic (fun ~sw:_ _ -> socket) in
      match
        let _, body =
          Cohttp_eio.Client.get ~sw client (Uri.of_string "http://localhost/")
        in
        Eio.Buf_read.(of_flow ~max_size:1024 body |> take_all)
      with
      | body -> Some body
      | exception Failure _ -> None
    in
    let head = "HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n" in
    let check name expected segments =
      Alcotest.(check (option string)) name expected (get segments)
    in
    check "CR and LF in separate reads" (Some "abc")
      [ head ^ "3\r"; "\nabc\r"; "\n0\r\n\r\n" ];
    check "chunk size cut to zero" None [ head ^ "3\r\nabc\r\n0" ];
    check "chunk size without LF" None [ head ^ "3\r\nabc\r\n0\r" ];
    check "chunk size without CR" None [ head ^ "3\nabc\r\n0\r\n\r\n" ]
  in
  let root socket =
    let () =
      Eio.Flow.write socket
        [ Cstruct.of_string "GET / HTTP/1.1\r\nconnection: close\r\n\r\n" ]
    in
    Alcotest.(check ~here:[%here] string)
      "response"
      "HTTP/1.1 200 OK\r\nconnection: close\r\ncontent-length: 4\r\n\r\nroot"
      Eio.Buf_read.(of_flow ~max_size:max_int socket |> take_all)
  and server_closes () =
    let check request =
      let socket = Eio.Net.connect ~sw env#net addr in
      Eio.Flow.copy_string request socket;
      ignore
        (Eio.Time.with_timeout_exn env#clock 5. (fun () ->
             Eio.Flow.read_all socket));
      check_conn_closed ()
    in
    check "GET / HTTP/1.1\r\nconnection: close\r\n\r\n";
    (* The second request is invalid. *)
    check "GET / HTTP/1.1\r\n\r\nGET / HTTP/1.1\r\nx\r\n\r\n"
  and server_stops () =
    (* The server is cancelled while the connection is open. *)
    let closed = ref false in
    let conn_closed _ =
      Eio.Fiber.yield ();
      closed := true
    in
    let server =
      Cohttp_eio.Server.make_response_action ~conn_closed ~callback ()
    in
    Eio.Switch.run @@ fun sw ->
    let listening =
      Eio.Net.listen env#net ~sw ~backlog:1
        (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
    in
    let client =
      Eio.Net.connect ~sw env#net (Eio.Net.listening_addr listening)
    in
    Eio.Fiber.first
      (fun () ->
        let socket, address = Eio.Net.accept ~sw listening in
        Cohttp_eio.Server.handle_connection server socket address)
      (fun () ->
        Eio.Flow.copy_string "GET / HTTP/1.1\r\n\r\n" client;
        Eio.Flow.read_exact client (Cstruct.create 1));
    Alcotest.(check bool) "conn_closed" true !closed
  and request_limit socket =
    let prefix = "GET / HTTP/1.1\r\nx: " in
    Eio.Flow.copy_string
      (prefix ^ String.make ((16 * 1024) - String.length prefix) 'a')
      socket;
    Eio.Flow.shutdown socket `Send;
    let input = Eio.Buf_read.of_flow ~max_size:1024 socket in
    Alcotest.(check string)
      "status" "HTTP/1.1 400 Bad Request" (Eio.Buf_read.line input)
  and response_limit socket =
    let client = Cohttp_eio.Client.make_generic (fun ~sw:_ _ -> socket) in
    Alcotest.check_raises "total size of header lines"
      (Failure "Response header too large") (fun () ->
        ignore
          (Cohttp_eio.Client.get ~sw client
             (Uri.of_string "http://localhost/headers")))
  and large_body socket =
    let client = Cohttp_eio.Client.make_generic (fun ~sw:_ _ -> socket) in
    let _, body =
      Cohttp_eio.Client.get ~sw client
        (Uri.of_string "http://localhost/large-body")
    in
    Alcotest.(check int)
      "streamed body" 20000
      (String.length Eio.Buf_read.(of_flow ~max_size:21000 body |> take_all))
  and head_response socket =
    let client = Cohttp_eio.Client.make_generic (fun ~sw:_ _ -> socket) in
    let headers = Http.Header.init_with "connection" "close" in
    let _, body =
      Cohttp_eio.Client.call ~sw ~headers client `HEAD
        (Uri.of_string "http://localhost/")
    in
    Alcotest.(check string)
      "no HEAD response body" ""
      Eio.Buf_read.(of_flow ~max_size:1024 body |> take_all)
  and missing socket =
    let () =
      Eio.Flow.write socket
        [
          Cstruct.of_string "GET /missing HTTP/1.1\r\nconnection: close\r\n\r\n";
        ]
    in
    Alcotest.(check ~here:[%here] string)
      "response"
      "HTTP/1.1 404 Not Found\r\nconnection: close\r\ncontent-length: 0\r\n\r\n"
      Eio.Buf_read.(of_flow ~max_size:max_int socket |> take_all)
  and streaming_response socket =
    let () =
      Eio.Flow.write socket
        [
          Cstruct.of_string "GET /stream HTTP/1.1\r\nconnection: close\r\n\r\n";
        ]
    in
    Alcotest.(check ~here:[%here] string)
      "response"
      "HTTP/1.1 200 OK\r\n\
       connection: close\r\n\
       transfer-encoding: chunked\r\n\
       \r\n\
       5\r\n\
       Hello\r\n\
       5\r\n\
       World\r\n\
       0\r\n\
       \r\n"
      Eio.Buf_read.(of_flow ~max_size:max_int socket |> take_all)
  and request_body socket =
    let () =
      Eio.Flow.write socket
        [
          Cstruct.of_string
            "POST /post HTTP/1.1\r\n\
             connection: close\r\n\
             content-length:12\r\n\
             \r\n\
             hello world!";
        ]
    in
    Alcotest.(check ~here:[%here] string)
      "response"
      "HTTP/1.1 200 OK\r\n\
       connection: close\r\n\
       transfer-encoding: chunked\r\n\
       \r\n\
       c\r\n\
       hello world!\r\n\
       0\r\n\
       \r\n"
      Eio.Buf_read.(of_flow ~max_size:max_int socket |> take_all)
  and get_body_framing socket =
    let embedded = "GET /missing HTTP/1.1\r\n\r\n" in
    let request =
      Printf.sprintf
        "GET /post HTTP/1.1\r\n\
         content-length: %d\r\n\
         \r\n\
         %sGET / HTTP/1.1\r\n\
         connection: close\r\n\
         \r\n"
        (String.length embedded) embedded
    in
    Eio.Flow.write socket [ Cstruct.of_string request ];
    let first_response =
      Printf.sprintf
        "HTTP/1.1 200 OK\r\n\
         connection: keep-alive\r\n\
         transfer-encoding: chunked\r\n\
         \r\n\
         %x\r\n\
         %s\r\n\
         0\r\n\
         \r\n"
        (String.length embedded) embedded
    in
    let second_response =
      "HTTP/1.1 200 OK\r\nconnection: close\r\ncontent-length: 4\r\n\r\nroot"
    in
    Alcotest.(check ~here:[%here] string)
      "two responses"
      (first_response ^ second_response)
      Eio.Buf_read.(of_flow ~max_size:max_int socket |> take_all)
  and unread_request_body socket =
    let unread_body =
      "GET /missing HTTP/1.1\r\nconnection: keep-alive\r\n\r\n"
    in
    let () =
      Eio.Flow.write socket
        [
          Cstruct.of_string
            (Printf.sprintf
               "POST /ignore HTTP/1.1\r\n\
                connection: keep-alive\r\n\
                content-length: %d\r\n\
                \r\n\
                %sGET / HTTP/1.1\r\n\
                connection: close\r\n\
                \r\n"
               (String.length unread_body)
               unread_body);
        ]
    in
    Alcotest.(check ~here:[%here] string)
      "response"
      "HTTP/1.1 200 OK\r\n\
       connection: keep-alive\r\n\
       content-length: 7\r\n\
       \r\n\
       ignoredHTTP/1.1 200 OK\r\n\
       connection: close\r\n\
       content-length: 4\r\n\
       \r\n\
       root"
      Eio.Buf_read.(of_flow ~max_size:max_int socket |> take_all)
  and response_close () =
    (* The request that follows the response is not served. *)
    let check path expected =
      let socket = Eio.Net.connect ~sw env#net addr in
      Eio.Flow.copy_string
        ("GET "
        ^ path
        ^ " HTTP/1.1\r\n\r\nGET / HTTP/1.1\r\nconnection: close\r\n\r\n")
        socket;
      Alcotest.(check string)
        path expected
        (Eio.Time.with_timeout_exn env#clock 5. (fun () ->
             Eio.Flow.read_all socket));
      check_conn_closed ()
    in
    check "/close"
      "HTTP/1.1 200 OK\r\nconnection: close\r\ncontent-length: 6\r\n\r\nclosed";
    check "/expert" "HTTP/1.1 200 OK\r\nconnection: close\r\n\r\nexpert";
    check "/upgrade"
      "HTTP/1.1 101 Switching Protocols\r\nconnection: upgrade\r\n\r\nexpert"
  and unread_body_limit socket =
    let limit = Cohttp.Request.Private.max_unread_body in
    let input = Eio.Buf_read.of_flow ~max_size:max_int socket in
    let post n =
      let response =
        "HTTP/1.1 200 OK\r\n\
         connection: keep-alive\r\n\
         content-length: 7\r\n\
         \r\n\
         ignored"
      in
      Eio.Flow.copy_string
        "POST /ignore HTTP/1.1\r\ntransfer-encoding: chunked\r\n\r\n" socket;
      Alcotest.(check string)
        "response" response
        (Eio.Buf_read.take (String.length response) input);
      Eio.Flow.copy_string
        (Printf.sprintf "%x\r\n%s\r\n" n (String.make n 'a'))
        socket
    in
    Eio.Time.with_timeout_exn env#clock 5. (fun () ->
        post limit;
        Eio.Flow.copy_string "0\r\n\r\n" socket;
        post (limit + 1);
        (* The body does not end, but the server closes the connection. *)
        Alcotest.(check bool)
          "connection closed" true
          (match Eio.Buf_read.at_end_of_input input with
          | closed -> closed
          | exception Eio.Io _ -> true))
  and chunked_request_body socket =
    let () =
      Eio.Flow.write socket
        [
          Cstruct.of_string
            "POST /post HTTP/1.1\r\n\
             connection: keep-alive\r\n\
             transfer-encoding: chunked\r\n\
             \r\n\
             5\r\n\
             hello\r\n\
             0\r\n\
             \r\n\
             GET / HTTP/1.1\r\n\
             connection: close\r\n\
             \r\n";
        ]
    in
    let () = Eio.Flow.shutdown socket `Send in
    Alcotest.(check ~here:[%here] string)
      "response"
      "HTTP/1.1 200 OK\r\n\
       connection: keep-alive\r\n\
       transfer-encoding: chunked\r\n\
       \r\n\
       5\r\n\
       hello\r\n\
       0\r\n\
       \r\n\
       HTTP/1.1 200 OK\r\n\
       connection: close\r\n\
       content-length: 4\r\n\
       \r\n\
       root"
      Eio.Buf_read.(of_flow ~max_size:max_int socket |> take_all)
  and expect_continue socket =
    let input = Eio.Buf_read.of_flow ~max_size:max_int socket in
    Eio.Flow.copy_string
      "POST /post HTTP/1.1\r\n\
       expect: 100-Continue\r\n\
       connection: close\r\n\
       content-length: 3\r\n\
       \r\n"
      socket;
    let interim =
      Eio.Time.with_timeout_exn env#clock 5. (fun () ->
          let status = Eio.Buf_read.line input in
          (status, Eio.Buf_read.line input))
    in
    Alcotest.(check (pair string string))
      "interim response"
      ("HTTP/1.1 100 Continue", "")
      interim;
    Eio.Flow.copy_string "abc" socket;
    Alcotest.(check string)
      "final response"
      "HTTP/1.1 200 OK\r\n\
       connection: close\r\n\
       transfer-encoding: chunked\r\n\
       \r\n\
       3\r\n\
       abc\r\n\
       0\r\n\
       \r\n"
      (Eio.Buf_read.take_all input)
  and request_without_length socket =
    let () =
      Eio.Flow.write socket
        [
          Cstruct.of_string
            "POST / HTTP/1.1\r\n\
             connection: keep-alive\r\n\
             \r\n\
             GET / HTTP/1.1\r\n\
             connection: close\r\n\
             \r\n";
        ]
    in
    let () = Eio.Flow.shutdown socket `Send in
    Alcotest.(check ~here:[%here] string)
      "response"
      "HTTP/1.1 200 OK\r\n\
       connection: keep-alive\r\n\
       content-length: 4\r\n\
       \r\n\
       rootHTTP/1.1 200 OK\r\n\
       connection: close\r\n\
       content-length: 4\r\n\
       \r\n\
       root"
      Eio.Buf_read.(of_flow ~max_size:max_int socket |> take_all)
  (* The body flow hands one chunk over in as many [single_read] calls as
     the reader's buffer needs. The second and later deliveries must continue
     from where the previous one stopped, not from the start of the chunk.
     The server writes [big_body] as one 3200-byte chunk (it fits the
     writer's buffer), so a 100-byte reader takes it in 32 deliveries. *)
  and partial_body_reads socket =
    let client = Cohttp_eio.Client.make_generic (fun ~sw:_ _uri -> socket) in
    let _response, body =
      Cohttp_eio.Client.get ~sw client (Uri.of_string "http://localhost/big")
    in
    let out = Buffer.create (String.length big_body) in
    let cs = Cstruct.create 100 in
    let rec loop () =
      match Eio.Flow.single_read body cs with
      | n ->
          Buffer.add_string out (Cstruct.to_string ~len:n cs);
          loop ()
      | exception End_of_file -> ()
    in
    let () = loop () in
    Alcotest.(check ~here:[%here] string)
      "body read 100 bytes at a time" big_body (Buffer.contents out)
  in
  Alcotest.run "cohttp-eio"
    [
      ( "cohttp-eio server",
        [
          Alcotest.test_case "interim response" `Quick interim_response;
          Alcotest.test_case "interim response limit" `Quick interim_limit;
          Alcotest.test_case "line endings" `Quick line_endings;
          test_case "root" root;
          Alcotest.test_case "conn_closed when the server closes" `Quick
            server_closes;
          Alcotest.test_case "conn_closed when the server stops" `Quick
            server_stops;
          test_case "request header limit" request_limit;
          test_case "response header limit" response_limit;
          test_case "body larger than header limit" large_body;
          test_case "HEAD length is metadata" head_response;
          test_case "missing" missing;
          test_case "streaming response" streaming_response;
          test_case "request body" request_body;
          test_case "GET body framing" get_body_framing;
          test_case "unread request body" unread_request_body;
          test_case "unread request body limit" unread_body_limit;
          Alcotest.test_case "connection closed by the response" `Quick
            response_close;
          test_case "chunked request body" chunked_request_body;
          test_case "expect continue" expect_continue;
          test_case "request without length" request_without_length;
          test_case "partial body reads" partial_body_reads;
        ] );
    ]
