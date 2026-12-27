open Cohttp_curl.Private

(* Reads one request, then sends a reply, for each of [replies]. *)
let serve listener on_line on_body replies =
  let fd, _ = Unix.accept listener in
  let input = Unix.in_channel_of_descr fd in
  let output = Unix.out_channel_of_descr fd in
  List.iter
    (fun reply ->
      let rec read_head length =
        match input_line input with
        | "\r" -> length
        | line ->
            on_line line;
            read_head
              (try Scanf.sscanf line "Content-Length: %d" Fun.id
               with Scanf.Scan_failure _ | End_of_file -> length)
      in
      let length = read_head 0 in
      on_body (really_input_string input length);
      output_string output reply;
      flush output)
    replies;
  close_in input

(* The outcome of the transfer, the body and the responses delivered. *)
let get ?(tunnel = false) ?headers ?(on_line = ignore) ?(on_body = ignore)
    ?(meth = `GET) ?(input = Source.empty) replies =
  let listener = Unix.socket PF_INET SOCK_STREAM 0 in
  Unix.bind listener (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen listener 1;
  let port =
    match Unix.getsockname listener with
    | ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  let server = Printf.sprintf "http://127.0.0.1:%d/" port in
  let responses = ref [] in
  let request =
    Request.create ~timeout_ms:3000 ?headers meth
      ~uri:(if tunnel then "http://example.invalid/" else server)
      ~input ~output:Sink.string
      ~on_response:(fun r -> responses := r :: !responses)
  in
  let h = Request.curl request in
  Curl.set_proxy h (if tunnel then server else "");
  Curl.set_httpproxytunnel h tunnel;
  let server = Thread.create (serve listener on_line on_body) replies in
  let result =
    Fun.protect
      ~finally:(fun () ->
        Curl.cleanup h;
        Unix.close listener)
      (fun () ->
        match Curl.perform h with
        | () -> Ok ()
        | exception Curl.CurlException (code, _, _) -> Error code)
  in
  Thread.join server;
  (result, Request.body request, !responses)

let test_final_response () =
  match
    get
      [
        "HTTP/1.1 100 Continue\r\n\
         X-Early: first\r\n\
         \r\n\
         HTTP/1.1 103 Early Hints\r\n\
         X-Early: second\r\n\
         \r\n\
         HTTP/1.1 200 OK\r\n\
         X-Final: a\r\n\
         \tb\r\n\
         Transfer-Encoding: chunked\r\n\
         \r\n\
         2\r\n\
         ok\r\n\
         0\r\n\
         X-Trailer: t\r\n\
         \r\n";
      ]
  with
  | Ok (), "ok", [ response ] ->
      let headers = Http.Response.headers response in
      assert (Http.Response.status response = `OK);
      assert (Http.Header.get headers "x-early" = None);
      assert (Http.Header.get headers "x-final" = Some "a b")
  | _ -> failwith "expected exactly one final response"

let test_proxy () =
  match
    get ~tunnel:true
      [
        "HTTP/1.1 200 Connection established\r\nVia: proxy\r\n\r\n";
        "HTTP/1.1 404 Not Found\r\nContent-Length: 2\r\n\r\nno";
      ]
  with
  | Ok (), "no", [ response ] ->
      assert (Http.Response.status response = `Not_found);
      assert (Http.Header.get (Http.Response.headers response) "via" = None)
  | _ -> failwith "expected only the response of the server"

let test_proxy_refusal () =
  match
    get ~tunnel:true [ "HTTP/1.1 403 Forbidden\r\nContent-Length: 0\r\n\r\n" ]
  with
  | Error _, _, [] -> ()
  | _ -> failwith "expected an error and no response"

let test_request_headers () =
  let lines = ref [] in
  let result, _, _ =
    get
      ~headers:
        (Http.Header.of_list
           [ ("X-A", "1"); ("X-B", "2"); ("X-A", "3"); ("X-C", "") ])
      ~on_line:(fun line -> if line.[0] = 'X' then lines := line :: !lines)
      [ "HTTP/1.1 204 No Content\r\n\r\n" ]
  in
  assert (result = Ok ());
  assert (List.rev !lines = [ "X-A: 1\r"; "X-B: 2\r"; "X-A: 3\r"; "X-C:\r" ])

let ok = "HTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\n"

let test_request_body () =
  List.iter
    (fun (meth, body) ->
      let request_line = ref None and received = ref None in
      let result, response, _ =
        get ~meth ~input:(Source.string body)
          ~on_line:(fun line ->
            if !request_line = None then request_line := Some line)
          ~on_body:(fun body -> received := Some body)
          [ ok ^ "ok" ]
      in
      assert (result = Ok ());
      assert (response = "ok");
      assert (!request_line = Some (Http.Method.to_string meth ^ " / HTTP/1.1\r"));
      assert (!received = Some body))
    [
      (`POST, "hello");
      (`POST, "");
      (`PUT, String.make 100_000 'a');
      (`Other "REPORT", "x");
    ]

(* The response to HEAD has the length of a body that does not follow. *)
let test_head () =
  match get ~meth:`HEAD [ ok ] with
  | Ok (), "", [ response ] -> assert (Http.Response.status response = `OK)
  | _ -> failwith "expected a response without a body"

let () =
  test_final_response ();
  test_proxy ();
  test_proxy_refusal ();
  test_request_headers ();
  test_request_body ();
  test_head ()
